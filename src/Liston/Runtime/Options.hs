-- | Command line. Claude Code starts the server without arguments.
module Liston.Runtime.Options (Command(..), parseCommand, usage) where

import qualified Data.Text as T
import Liston.Core.Version

data Command = Serve (Maybe FilePath) | Install | Uninstall | HookGuard | ShowVersion | ShowHelp
  deriving (Eq, Show)

parseCommand :: [String] -> Either String Command
parseCommand = \case
  [] -> Right (Serve Nothing)
  ["--root", root] | not (null root) -> Right (Serve (Just root))
  ["install"] -> Right Install
  ["uninstall"] -> Right Uninstall
  ["--hook-guard"] -> Right HookGuard
  arguments
    | any (`elem` ["--help", "-h", "help"]) arguments -> Right ShowHelp
    | any (`elem` ["--version", "-V"]) arguments -> Right ShowVersion
    | otherwise -> Left ("Unknown or incomplete arguments: " ++ unwords arguments ++ "\nRun liston-mcp --help for the list.")

usage :: String
usage = unlines
  [ "Liston " ++ T.unpack version ++ " - local code and data graph for coding agents"
  , ""
  , "  liston-mcp install      Add Liston to Claude Code for all projects"
  , "  liston-mcp uninstall    Remove it from Claude Code"
  , ""
  , "After that Claude Code starts Liston by itself. For other MCP clients:"
  , ""
  , "  liston-mcp              Serve MCP on standard input and output"
  , "  liston-mcp --root DIR   The same for a given project instead of the current directory"
  , ""
  , "  --hook-guard            Claude Code PreToolUse hook (JSON on standard input)"
  , "  --version, --help"
  ]
