-- | The eleven public tools: schemas, argument handling and dispatch.
module Liston.MCP.Tools (ToolEnv(..), toolDefinitions, toolNames, callTool) where

import Control.Exception (IOException, SomeAsyncException(..), SomeException, fromException, throwIO, try)
import qualified Data.Aeson as A
import Data.Aeson (Value, object, (.=))
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy as BL
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Liston.Core.Text
import Liston.Core.Types
import Liston.Index.Service
import Liston.Query.Architecture
import Liston.Query.Diff
import Liston.Query.EditContext
import Liston.Query.Graph
import Liston.Query.Impact
import Liston.Query.Rename
import Liston.Query.Search
import Liston.Query.Telemetry
import Liston.Query.Tests
import Liston.Query.Translations
import System.IO.Error (ioeGetErrorString, isUserError)

data ToolEnv = ToolEnv
  { toolIndexer :: Indexer
  , toolDefaultRoot :: FilePath
  }

data Param = Param { pName :: Text, pType :: Text, pRequired :: Bool, pDescription :: Text, pEnum :: [Text] }

data Tool = Tool { tName :: Text, tDescription :: Text, tReadOnly :: Bool, tParams :: [Param] }

toolNames :: [Text]
toolNames = map tName tools

tools :: [Tool]
tools =
  [ Tool "get_edit_context"
      "Get everything needed to edit one symbol: its source, callers, dependencies, tests and shared literals, within a token budget. Use it instead of reading whole files."
      True [symbol, project, int "budget_tokens" "Approximate output budget, 500–4000 tokens; default 4000."]
  , Tool "check_rename_or_delete"
      "Before renaming or deleting a symbol: confirmed, probable and textual references. Static analysis cannot prove that a symbol is unused."
      True [symbol, project]
  , Tool "search_symbols"
      "Find declarations by name, words of a name, documentation or path. Returns locations and signatures."
      True [req "query" "Name, part of a name, or several words.", project, opt "kind" "Restrict to a kind such as function, method, class, interface, type, table, datakey or locale_message.", int "limit" "Maximum results, 1–100; default 25."]
  , Tool "get_symbol_impact"
      "List what depends on a symbol, directly and transitively."
      True [symbol, int "depth" "Traversal depth, 0–8; default 2.", int "max_lines" "Maximum output lines, 1–2000; default 300.", int "max_tokens" "Approximate output budget, 100–8000 tokens; default 800.", (opt "output_format" "Output format; default markdown.") { pEnum = ["markdown", "compact", "json"] }, project]
  , Tool "find_flow"
      "Find the shortest path by which one symbol reaches another through calls, events and HTTP endpoints."
      True [req "from_symbol" "Where the flow starts.", req "to_symbol" "Where the flow should arrive.", int "max_depth" "Maximum number of steps, 1–16; default 8.", (opt "output_format" "Output format; default markdown.") { pEnum = ["markdown", "json"] }, project]
  , Tool "tests_for" "List the tests that reach a symbol, directly or through other code." True [symbol, project]
  , Tool "get_diff_impact"
      "Analyse a git diff: touched and removed symbols, changed signatures, dependents and the tests to run."
      True [opt "base_ref" "Revision to compare the working tree with; default HEAD. Use \"working\" for unstaged changes only.", project]
  , Tool "check_translations" "Audit translation catalogues against the code: missing, empty, duplicate and unused keys, placeholders and plural forms." True [project]
  , Tool "get_architecture_map" "Overview of an unfamiliar project: areas, dependencies, central symbols, endpoints and import cycles." True [project, int "top_n" "Entries per section, 1–50; default 15."]
  , Tool "reindex_project" "Update the index now. Queries already do this automatically; use force to rebuild from scratch." False [project, bool "force" "Rebuild the whole index; default false."]
  , Tool "get_token_savings" "Local statistics: size of the answers compared with the files behind them." False [project, bool "reset" "Clear the statistics after reporting; default false."]
  ]
  where
    symbol = req "symbol" "Symbol name, qualified name (Class.method), node ID or path:line."
    project = opt "project_path" "Absolute path of another project. Omit it for the current project."
    req name = \d -> Param name "string" True d []
    opt name = \d -> Param name "string" False d []
    int name = \d -> Param name "integer" False d []
    bool name = \d -> Param name "boolean" False d []

toolDefinitions :: [Value]
toolDefinitions =
  [ object
      [ "name" .= tName t, "description" .= tDescription t
      , "inputSchema" .= object
          [ "type" .= ("object" :: Text)
          , "properties" .= object [ K.fromText (pName p) .= object (["type" .= pType p, "description" .= pDescription p] ++ ["enum" .= pEnum p | not (null (pEnum p))]) | p <- tParams t ]
          , "required" .= [pName p | p <- tParams t, pRequired p]
          , "additionalProperties" .= False ]
      , "annotations" .= object ["readOnlyHint" .= tReadOnly t, "destructiveHint" .= False, "idempotentHint" .= True, "openWorldHint" .= False] ]
  | t <- tools ]

type Args = KM.KeyMap Value

-- | 'Left' is an error the model can read and correct.
callTool :: ToolEnv -> Text -> Args -> IO (Either Text Text)
callTool env name arguments = case [t | t <- tools, tName t == name] of
  [] -> pure (Left ("Unknown tool: " <> name))
  tool : _ -> case validate tool arguments of
    Just problem -> pure (Left problem)
    Nothing -> do
      result <- try (run env name arguments)
      case result of
        Right outcome -> pure outcome
        Left e
          | Just (SomeAsyncException _) <- fromException e -> throwIO e
          | Just io <- fromException e, isUserError io -> pure (Left (T.pack (ioeGetErrorString io)))
          | Just io <- fromException e -> pure (Left (tshow (io :: IOException)))
          | otherwise -> pure (Left ("Internal error: " <> tshow (e :: SomeException)))

validate :: Tool -> Args -> Maybe Text
validate tool arguments
  | unknown : _ <- [K.toText k | k <- KM.keys arguments, K.toText k `notElem` map pName (tParams tool)] =
      Just ("Unknown argument '" <> unknown <> "'. Expected: " <> T.intercalate ", " (map pName (tParams tool)) <> ".")
  | problem : _ <- [e | p <- tParams tool, Just e <- [check p (KM.lookup (K.fromText (pName p)) arguments)]] = Just problem
  | otherwise = Nothing
  where
    check p Nothing = missing p
    check p (Just A.Null) = missing p
    check p (Just value) = case (pType p, value) of
      ("string", A.String s) | pRequired p, T.null (T.strip s) -> Just ("'" <> pName p <> "' must not be empty.")
                             | not (null (pEnum p)), T.toLower s `notElem` pEnum p -> Just ("'" <> pName p <> "' must be one of: " <> T.intercalate ", " (pEnum p) <> ".")
                             | otherwise -> Nothing
      ("integer", A.Number _) | Just _ <- (decode value :: Maybe Int) -> Nothing
      ("boolean", A.Bool _) -> Nothing
      _ -> Just ("'" <> pName p <> "' must be of type " <> pType p <> ".")
    missing p = if pRequired p then Just ("Missing required argument '" <> pName p <> "'.") else Nothing

decode :: A.FromJSON a => Value -> Maybe a
decode value = case A.fromJSON value of { A.Success a -> Just a; A.Error _ -> Nothing }

run :: ToolEnv -> Text -> Args -> IO (Either Text Text)
run env name arguments = case name of
  "get_token_savings" -> do
    root <- resolveRoot requestedRoot
    Right <$> savingsReport root (flag "reset")
  "reindex_project" -> do
    snapshot <- refresh (toolIndexer env) (flag "force") requestedRoot
    let s = snapStats snapshot
    pure (Right (T.unlines (
      [ "Index of " <> T.pack (snapRoot snapshot) <> " is current.", ""
      , "- Files: " <> tshow (statFiles s) <> " (" <> tshow (statUpdated s) <> " updated, " <> tshow (statRemoved s) <> " removed)"
      , "- Symbols: " <> tshow (statSymbols s)
      , "- References: " <> tshow (statEdges s) <> ", " <> tshow (statResolved s) <> " linked to a declaration in the project" ]
      ++ ["- Not parsed: " <> T.pack p <> " (" <> e <> ")" | (p, e) <- take 10 (statErrors s)])))
  _ -> do
    snapshot <- refresh (toolIndexer env) False requestedRoot
    let graph = snapGraph snapshot
        root = snapRoot snapshot
        finish used out = do
          let paths = Set.fromList (map nodeFilePath used)
              whole = sum [fromIntegral (fileRecordSize r) | p <- Set.toList paths, Just r <- [Map.lookup p (snapFiles snapshot)]] `div` 4
          recordUsage root name (estimateTokens out) whole
          pure (Right out)
        withSymbol key continue = case lookupSymbol graph (text' key) of
          Found n -> continue n
          Ambiguous found -> finish [] (ambiguous (text' key) found)
          Missing suggestions -> finish [] (notFound (text' key) suggestions)
        neighbours n = n : [m | e <- incoming graph (nodeId n), Just m <- [sourceNode graph e]]
    case name of
      "get_edit_context" -> withSymbol "symbol" $ \n -> editContext graph root n (number "budget_tokens" 500 4000 4000) >>= finish (neighbours n)
      "check_rename_or_delete" -> withSymbol "symbol" $ \n -> checkRename graph root (Map.keys (snapFiles snapshot)) n >>= finish (neighbours n)
      "search_symbols" -> case searchSymbols graph (text' "query") (string "kind") (number "limit" 1 100 25) of
        Left problem -> pure (Left problem)
        Right (found, out) -> finish found out
      "get_symbol_impact" -> withSymbol "symbol" $ \n ->
        let (render, json, used) = symbolImpact graph n (number "depth" 0 8 2) (number "max_lines" 1 2000 300) (number "max_tokens" 100 8000 800)
        in finish (n : used) (case format of { "json" -> encode json; "compact" -> render True; _ -> render False })
      "find_flow" -> withSymbol "from_symbol" $ \from -> withSymbol "to_symbol" $ \to ->
        let (out, json, used) = findFlow graph from to (number "max_depth" 1 16 8)
        in finish used (if format == "json" then encode json else out)
      "tests_for" -> withSymbol "symbol" $ \n -> finish (neighbours n) (testsFor graph n)
      "get_diff_impact" -> diffImpact graph root (fromMaybe "HEAD" (string "base_ref")) >>= \(out, used) -> finish used out
      "check_translations" -> finish [] (translationReport graph (snapIssues snapshot))
      _ -> finish [] (architectureMap graph (number "top_n" 1 50 15))
  where
    requestedRoot = maybe (toolDefaultRoot env) T.unpack (string "project_path")
    value key = KM.lookup (K.fromText key) arguments
    string key = value key >>= decode >>= \s -> if T.null (T.strip s) then Nothing else Just (T.strip s)
    text' = fromMaybe "" . string
    number key low high fallback = max low (min high (fromMaybe fallback (value key >>= decode)))
    flag key = fromMaybe False (value key >>= decode)
    format = maybe "markdown" T.toLower (string "output_format")
    encode = TE.decodeUtf8Lenient . BL.toStrict . A.encode
