-- | Finds the files worth indexing and notices which ones changed.
module Liston.Index.Scanner
  ( Scan(..)
  , scanProject
  , isIgnoredByDefault
  , supportedExtensions
  , readFileRecord
  , parseRule
  , ignoredBy
  ) where

import Control.Exception (IOException, handle)
import qualified Crypto.Hash.SHA1 as SHA1
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.Char (isSpace, toLower)
import Data.List (isPrefixOf, sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Liston.Core.Text
import Liston.Core.Types
import Liston.Index.ProjectConfig (isConfigFile)
import Liston.Parser.TreeSitter (langForPath, sourceExtensions)
import System.Directory
import System.FilePath (splitDirectories, takeExtension, (</>))
import System.FilePattern ((?==))

data Scan = Scan
  { scanRecords :: [FileRecord]   -- ^ hashes of unchanged files come from the previous index
  , scanConfigs :: [FilePath]
  } deriving (Eq, Show)

supportedExtensions :: [String]
supportedExtensions = sourceExtensions ++ [".json", ".po", ".yaml", ".yml", ".toml"]

isIgnoredByDefault :: FilePath -> Bool
isIgnoredByDefault name = name `elem` names || any (`isPrefixOf` name) [".aider", ".code_graph", "dist-newstyle"]
  where
    names =
      [ ".git", ".claude", ".idea", ".vscode", ".hg", ".svn", ".venv", "venv", "__pycache__", ".pytest_cache", ".mypy_cache"
      , ".ruff_cache", ".tox", "node_modules", "bower_components", "dist", "build", "target", "vendor", ".next", ".nuxt", ".svelte-kit"
      , ".gradle", ".terraform", ".cache", "coverage", "templates_c", ".liston" ]

-- | Tool settings and lock files are configuration of other programs.
skippedNames :: [String]
skippedNames =
  [ "package-lock.json", "npm-shrinkwrap.json", "composer.json", "composer.lock", "settings.json", "settings.local.json", "launch.json"
  , "tasks.json", ".mcp.json", "pnpm-lock.yaml", "Cargo.lock", "poetry.lock", "uv.lock" ]

maxSourceBytes, maxDataBytes :: Integer
maxSourceBytes = 1500000
maxDataBytes = 1000000

-- | @scanProject previous root@. A file whose size and modification time are
-- unchanged keeps its record without being read.
scanProject :: Map.Map FilePath FileRecord -> FilePath -> IO Scan
scanProject previous root = do
  (records, configs) <- walk "" []
  pure (Scan records configs)
  where
    walk relativeDir inherited = do
      let directory = root </> relativeDir
      own <- concat <$> mapM (readRules directory relativeDir) [".gitignore", ".listonignore"]
      let rules = inherited ++ own
      names <- sort <$> orElse [] (listDirectory directory)
      mconcat <$> mapM (visit relativeDir rules) names
    visit relativeDir rules name = do
      let relative = if null relativeDir then name else relativeDir </> name
          absolute = root </> relative
      symbolic <- orElse True (pathIsSymbolicLink absolute)
      isDirectory <- if symbolic then pure False else doesDirectoryExist absolute
      case () of
        _ | symbolic -> pure mempty
          | isDirectory ->
              if isIgnoredByDefault name || ignoredBy rules relative True then pure mempty else do
                -- Submodules and nested clones are projects of their own.
                nested <- (||) <$> doesDirectoryExist (absolute </> ".git") <*> doesFileExist (absolute </> ".git")
                if nested then pure mempty else walk relative rules
          | ignoredBy rules relative False -> pure mempty
          | isConfigFile name -> pure ([], [relative])
          | name `elem` skippedNames -> pure mempty
          | Just kind <- classifyFile relative -> do
              record <- readFileRecord previous root relative kind
              pure (maybe [] pure record, [])
          | otherwise -> pure mempty

classifyFile :: FilePath -> Maybe FileKind
classifyFile path = case map toLower (takeExtension path) of
  ".json" -> Just JsonDataFile
  ".po" -> Just GettextPoFile
  ext | ext `elem` supportedExtensions || isJust (langForPath path) -> Just SourceFile
  _ -> Nothing

readFileRecord :: Map.Map FilePath FileRecord -> FilePath -> FilePath -> FileKind -> IO (Maybe FileRecord)
readFileRecord previous root relative kind = orElse Nothing $ do
  let absolute = root </> relative
  size <- getFileSize absolute
  modified <- getModificationTime absolute
  let mtime = floor (utcTimeToPOSIXSeconds modified * 1000000)
      isData = kind /= SourceFile || takeExtension relative `elem` [".yaml", ".yml", ".toml"]
  case Map.lookup relative previous of
    Just old | fileRecordSize old == size, fileRecordMtime old == mtime -> pure (Just old)
    _ | size > (if isData then maxDataBytes else maxSourceBytes) -> pure Nothing
      | otherwise -> do
          bytes <- BS.readFile absolute
          -- NUL bytes mean the extension lies about the content.
          pure $ if BS.elem 0 (BS.take 8000 bytes) || minified bytes then Nothing else Just FileRecord
            { fileRecordPath = relative
            , fileRecordKind = kind
            , fileRecordHash = hexDigest (SHA1.hash bytes)
            , fileRecordMtime = mtime
            , fileRecordSize = size
            }
  where
    minified bytes = takeExtension relative `elem` [".js", ".mjs", ".cjs"]
      && BS.length bytes > 20000 && BS.length bytes `div` (BS.count 10 bytes + 1) > 1000

hexDigest :: BS.ByteString -> Text
hexDigest = TE.decodeUtf8 . BL.toStrict . BB.toLazyByteString . BB.byteStringHex

orElse :: a -> IO a -> IO a
orElse fallback = handle (\e -> const (pure fallback) (e :: IOException))

-- Ignore rules ---------------------------------------------------------------

data IgnoreRule = IgnoreRule
  { ruleBase :: FilePath
  , rulePattern :: FilePath
  , ruleNegated :: Bool
  , ruleDirectoryOnly :: Bool
  } deriving (Eq, Show)

readRules :: FilePath -> FilePath -> FilePath -> IO [IgnoreRule]
readRules directory base name = maybe [] (mapMaybe (parseRule base) . T.lines) <$> readTextFile (directory </> name)

parseRule :: FilePath -> Text -> Maybe IgnoreRule
parseRule base raw
  | T.null line || T.isPrefixOf "#" line || T.null body = Nothing
  | otherwise = Just (IgnoreRule base pattern negated (T.isSuffixOf "/" unescaped))
  where
    line = T.dropWhileEnd isSpace raw
    (negated, unescaped) = case T.stripPrefix "!" line of
      Just rest -> (True, rest)
      Nothing -> (False, maybe line id (T.stripPrefix "\\" line))
    body = T.dropAround (== '/') unescaped
    -- Only patterns without an inner or leading slash match at any depth.
    anchored = T.isInfixOf "/" (T.dropWhileEnd (== '/') unescaped)
    pattern = (if anchored then "" else "**/") ++ T.unpack body

-- | Later rules win, exactly as in git. Excluded directories are never entered,
-- so a file only has to be compared with the rules themselves.
ignoredBy :: [IgnoreRule] -> FilePath -> Bool -> Bool
ignoredBy rules path isDirectory = foldl (\ignored rule -> if matches rule then not (ruleNegated rule) else ignored) False rules
  where
    matches rule = (isDirectory || not (ruleDirectoryOnly rule)) && rulePattern rule ?== relativeTo (ruleBase rule)
    relativeTo base = foldr (\part rest -> if null rest then part else part ++ "/" ++ rest) "" (drop (length (splitDirectories base)) (splitDirectories path))
