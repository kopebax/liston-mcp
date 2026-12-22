-- | Registers Liston with Claude Code as a user-wide plugin, which brings the
-- MCP server and the hook in one step. Claude Code edits its own settings.
module Liston.Hooks.Install (install, uninstall, pluginFiles) where

import Control.Exception (IOException, throwIO, try)
import Control.Monad (forM_, void, when)
import qualified Data.Aeson as A
import Data.Aeson (Value, object, (.=))
import qualified Data.ByteString.Lazy as BL
import Data.Text (Text)
import qualified Data.Text as T
import Liston.Core.Version
import System.Directory
import System.Environment (getExecutablePath)
import System.Exit (ExitCode(..))
import System.FilePath (takeDirectory, (</>))
import System.Process (readProcessWithExitCode)

pluginDirectory :: IO FilePath
pluginDirectory = (</> "claude-plugin") <$> getXdgDirectory XdgData "liston"

install :: IO ()
install = do
  claude <- findClaude
  executable <- getExecutablePath
  directory <- pluginDirectory
  forM_ (pluginFiles executable) $ \(path, content) -> do
    createDirectoryIfMissing True (takeDirectory (directory </> path))
    BL.writeFile (directory </> path) (A.encode content <> "\n")
  -- Start from a clean state, so that a second run updates the first.
  void (run claude ["plugin", "marketplace", "remove", "liston"])
  must claude ["plugin", "marketplace", "add", directory]
  must claude ["plugin", "install", "liston@liston", "--scope", "user"]
  putStrLn "Liston is installed. Start claude in any project; nothing else is needed."
  putStrLn "Sessions that are already open need a restart."

uninstall :: IO ()
uninstall = do
  claude <- findClaude
  directory <- pluginDirectory
  void (run claude ["plugin", "uninstall", "liston@liston"])
  void (run claude ["plugin", "marketplace", "remove", "liston"])
  present <- doesDirectoryExist directory
  when present (removeDirectoryRecursive directory)
  executable <- getExecutablePath
  putStrLn ("Liston was removed from Claude Code. The program itself is still at " ++ executable ++ ";")
  putStrLn "projects keep their .liston directory until you delete it."

findClaude :: IO FilePath
findClaude = findExecutable "claude" >>= maybe (throwIO (userError "Claude Code was not found on the PATH. Install it, then run: liston-mcp install")) pure

run :: FilePath -> [String] -> IO (Either String ())
run command arguments = do
  outcome <- try (readProcessWithExitCode command arguments "")
  pure $ case outcome of
    Right (ExitSuccess, _, _) -> Right ()
    Right (_, out, err) -> Left (out ++ err)
    Left e -> Left (show (e :: IOException))

must :: FilePath -> [String] -> IO ()
must command arguments = run command arguments >>= \case
  Right () -> pure ()
  Left problem -> throwIO (userError ("`claude " ++ unwords arguments ++ "` failed:\n" ++ problem))

-- | A marketplace with one plugin. The program stays outside of it, so an
-- update only has to replace the program.
pluginFiles :: FilePath -> [(FilePath, Value)]
pluginFiles executable =
  [ (".claude-plugin/marketplace.json", object
      [ "name" .= name, "owner" .= object ["name" .= ("Liston contributors" :: Text)]
      , "plugins" .= [object ["name" .= name, "source" .= ("./liston" :: Text), "description" .= description]] ])
  , ("liston/.claude-plugin/plugin.json", object ["name" .= name, "version" .= version, "description" .= description])
  , ("liston/.mcp.json", object ["mcpServers" .= object ["liston" .= object ["command" .= executable, "args" .= ([] :: [Text])]]])
  , ("liston/hooks/hooks.json", object ["hooks" .= object ["PreToolUse" .=
      [ object [ "matcher" .= ("Read|Grep|mcp__.*liston__.*" :: Text)
               , "hooks" .= [object ["type" .= ("command" :: Text), "command" .= (quoted executable <> " --hook-guard"), "timeout" .= (5 :: Int)]] ] ]]])
  ]
  where
    name = "liston" :: Text
    description = "Local code and data graph: precise context instead of whole files" :: Text

quoted :: FilePath -> Text
quoted path = "'" <> T.replace "'" "'\\''" (T.pack path) <> "'"
