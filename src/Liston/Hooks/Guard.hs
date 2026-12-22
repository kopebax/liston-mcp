-- | Claude Code PreToolUse hook. It turns whole-file reads of large source
-- files into targeted ones, tells Grep where an indexed symbol lives, and
-- approves Liston's own tools, which only read the project they are used in.
--
-- The hook fails open: without an index, or on any error, it stays silent and
-- the tool call goes ahead.
module Liston.Hooks.Guard (runHookGuard, guardDecision) where

import Control.Exception (SomeException, try)
import qualified Data.Aeson as A
import Data.Aeson (Value, object, (.=))
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Char (isAlpha, isAlphaNum)
import Data.List (isPrefixOf)
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import Liston.Core.Text
import Liston.Core.Types
import Liston.Index.Project
import Liston.MCP.Tools (toolNames)
import Liston.Parser.TreeSitter (langForPath)
import Liston.Storage.SQLite
import System.Directory (canonicalizePath, doesFileExist)
import System.FilePath (makeRelative, splitDirectories, takeDirectory, (</>))
import System.IO (hFlush, stdout)

-- | Files up to this length may be read whole; longer reads need a window.
maxLines :: Int
maxLines = 300

runHookGuard :: IO ()
runHookGuard = do
  input <- BS.getContents
  outcome <- try (maybe (pure Nothing) guardDecision (A.decodeStrict' input)) :: IO (Either SomeException (Maybe Value))
  case outcome of
    Right (Just answer) -> BL.putStr (A.encode answer <> "\n") >> hFlush stdout
    _ -> pure ()

guardDecision :: Value -> IO (Maybe Value)
guardDecision payload = case (text "tool_name" payload, at "tool_input" payload) of
  (Just "Read", Just input) | Just path <- text "file_path" input -> guardRead (cwd </> T.unpack path) (number "limit" input)
  (Just "Grep", Just input) | Just pattern <- text "pattern" input -> hintGrep cwd (T.strip pattern)
  (Just name, input) | "mcp__" `T.isPrefixOf` name, any (`T.isSuffixOf` name) (map ("liston__" <>) toolNames) -> approve cwd (input >>= text "project_path")
  _ -> pure Nothing
  where cwd = maybe "." T.unpack (text "cwd" payload)

-- | Another project than the current one is still a question for the user.
approve :: FilePath -> Maybe Text -> IO (Maybe Value)
approve cwd requested = do
  (root, _) <- currentProject cwd
  target <- maybe (pure root) (canonicalizePath . (cwd </>) . T.unpack) requested
  pure (if not (isInside root target) then Nothing else Just (object ["hookSpecificOutput" .= object
    [ "hookEventName" .= ("PreToolUse" :: Text), "permissionDecision" .= ("allow" :: Text)
    , "permissionDecisionReason" .= ("Liston only reads this project" :: Text) ]]))
  where isInside root target = splitDirectories root `isPrefixOf` splitDirectories target

guardRead :: FilePath -> Maybe Int -> IO (Maybe Value)
guardRead requested limit
  | not (isJust (langForPath requested)) || maybe False (\n -> n > 0 && n <= maxLines) limit = pure Nothing
  | otherwise = do
      exists <- doesFileExist requested
      if not exists then pure Nothing else do
        path <- canonicalizePath requested
        count <- BS.count 10 <$> BS.readFile path
        root <- if count > maxLines then indexedRoot (takeDirectory path) else pure Nothing
        case root of
          Nothing -> pure Nothing
          Just found -> do
            let relative = makeRelative found path
            nodes <- withReadOnlyDatabase found (`nodesInFile` relative)
            let outline = [n | n <- nodes, nodeKind n `elem` [FunctionSymbol, MethodSymbol, ClassSymbol, InterfaceSymbol, StructSymbol, TraitSymbol, EnumSymbol, TypeSymbol]]
            -- A file that is not in the index has no better alternative.
            pure (if null outline then Nothing else Just (deny (reason relative count outline)))
  where
    reason relative count outline = T.unlines $
      [ T.pack relative <> " has " <> tshow count <> " lines. Read only what you need: call get_edit_context for a symbol, or Read with offset and limit (at most " <> tshow maxLines <> " lines)."
      , "Declarations in this file:" ]
      ++ ["  " <> tshow (nodeStartLine n) <> "-" <> tshow (nodeEndLine n) <> "  " <> clip 110 (if T.null (nodeSignature n) then nodeQualifiedName n else nodeSignature n) | n <- take 40 outline]
      ++ ["  … " <> tshow (length outline - 40) <> " more" | length outline > 40]
    deny why = object ["hookSpecificOutput" .= object ["hookEventName" .= ("PreToolUse" :: Text), "permissionDecision" .= ("deny" :: Text), "permissionDecisionReason" .= why]]

hintGrep :: FilePath -> Text -> IO (Maybe Value)
hintGrep cwd pattern
  | not symbolLike = pure Nothing
  | otherwise = indexedRoot cwd >>= \case
      Nothing -> pure Nothing
      Just root -> do
        found <- filter ((`notElem` [DataKeySymbol, ModuleSymbol, FileSymbol]) . nodeKind) <$> withReadOnlyDatabase root (`nodesNamed` pattern)
        pure $ if null found then Nothing else Just $ object ["hookSpecificOutput" .= object
          [ "hookEventName" .= ("PreToolUse" :: Text)
          , "additionalContext" .= ("Liston has `" <> pattern <> "` indexed: " <> T.intercalate ", " [nodeQualifiedName n <> " at " <> T.pack (nodeFilePath n) <> ":" <> tshow (nodeStartLine n) | n <- take 5 found]
              <> ". get_edit_context returns its source with callers and tests.") ]]
  where
    symbolLike = T.length pattern >= 3 && T.length pattern <= 80 && T.all (\c -> isAlphaNum c || c `elem` ("_." :: String)) pattern && T.any isAlpha pattern

-- | The nearest directory above that has an index.
indexedRoot :: FilePath -> IO (Maybe FilePath)
indexedRoot start = canonicalizePath start >>= go
  where
    go directory = do
      found <- doesFileExist (databasePath directory)
      let parent = takeDirectory directory
      if found then pure (Just directory) else if parent == directory then pure Nothing else go parent

at :: Text -> Value -> Maybe Value
at key = \case
  A.Object table -> KM.lookup (K.fromText key) table
  _ -> Nothing

text :: Text -> Value -> Maybe Text
text key value = case at key value of
  Just (A.String found) -> Just found
  _ -> Nothing

number :: Text -> Value -> Maybe Int
number key value = at key value >>= \found -> case A.fromJSON found of
  A.Success n -> Just n
  A.Error _ -> Nothing
