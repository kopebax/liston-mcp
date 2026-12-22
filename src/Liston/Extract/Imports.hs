-- | Import statements, normalised across languages.
--
-- Every import edge starts at the module node. The target name is the module
-- specifier and the receiver is the local binding:
--
--   * @local|original@ — one imported name
--   * @local|*@        — a namespace or module object
--   * @*@              — every public name becomes visible
--   * nothing          — a side-effect import
module Liston.Extract.Imports (importEdges, exportEdges) where

import Control.Monad (forM_, when)
import Control.Monad.Reader (ask)
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Liston.Core.Types
import Liston.Extract.Base
import Liston.Parser.TreeSitter

emitImport :: Node -> Text -> Maybe Text -> Extract ()
emitImport node spec binding = do
  env <- ask
  when (not (T.null spec)) $ edgeFrom (moduleId (envPath env)) Imports spec binding node

named :: Text -> Text -> Maybe Text
named local original = Just (local <> "|" <> original)

importEdges :: Node -> Extract ()
importEdges node = do
  env <- ask
  let t = textOf env
      lit = stringLiteral env
  case (envLang env, nType node) of
    (lang, "import_statement") | isJs lang ->
      forM_ (field "source" node >>= lit) $ \spec -> do
        let clause = maybe [] namedKids (childOf ["import_clause"] node)
            bindings = concatMap (jsBinding env) clause
        if null bindings then emitImport node spec Nothing else mapM_ (emitImport node spec . Just) bindings
    (lang, "export_statement") | isJs lang ->
      forM_ (field "source" node >>= lit) $ \spec -> do
        let specifiers = maybe [] namedKids (childOf ["export_clause"] node)
        if null specifiers
          then emitImport node spec (Just "*")
          else forM_ specifiers $ \s -> do
            let original = maybe "" t (field "name" s)
            emitImport s spec (named (maybe original t (field "alias" s)) original)
    (lang, "variable_declarator") | isJs lang, Just spec <- field "value" node >>= requireSpec env ->
      forM_ (field "name" node) $ \target -> case nType target of
        "identifier" -> emitImport node spec (named (t target) "*")
        _ -> forM_ (namedKids target) $ \part -> case nType part of
          "pair_pattern" -> forM_ ((,) <$> field "key" part <*> field "value" part) $ \(k, v) ->
            emitImport part spec (named (t v) (t k))
          _ -> emitImport part spec (named (t part) (t part))
    (lang, "expression_statement") | isJs lang, Just spec <- listToMaybe (namedKids node) >>= requireSpec env ->
      emitImport node spec Nothing
    (Python, "import_statement") -> forM_ (fields "name" node) $ \item -> case nType item of
      "aliased_import" -> forM_ (field "name" item) $ \n ->
        emitImport item (t n) (named (maybe (t n) t (field "alias" item)) "*")
      _ -> emitImport item (t item) (named (t item) "*")
    (Python, "import_from_statement") -> do
      let spec = maybe "" (T.filter (/= ' ') . t) (field "module_name" node)
      when (isJust (childOf ["wildcard_import"] node)) $ emitImport node spec (Just "*")
      forM_ (fields "name" node) $ \item -> case nType item of
        "aliased_import" -> forM_ (field "name" item) $ \n ->
          emitImport item spec (named (maybe (t n) t (field "alias" item)) (t n))
        _ -> emitImport item spec (named (t item) (t item))
    (Go, "import_spec") -> forM_ (field "path" node >>= lit) $ \spec ->
      case t <$> field "name" node of
        Just "." -> emitImport node spec (Just "*")
        Just "_" -> emitImport node spec Nothing
        Just alias -> emitImport node spec (named alias "*")
        Nothing -> emitImport node spec (named (goPackageName spec) "*")
    (Rust, "use_declaration") -> forM_ (field "argument" node) $ \argument ->
      forM_ (rustUse env [] argument) $ \(spec, binding) -> emitImport node spec (Just binding)
    (Rust, "mod_item") | Nothing <- field "body" node -> forM_ (field "name" node) $ \n ->
      emitImport node ("mod:" <> t n) (named (t n) "*")
    (Java, "import_declaration") -> do
      let isStatic = any ((== "static") . nType) (nKids node)
          path = maybe "" t (childOf ["scoped_identifier", "identifier"] node)
          (prefix, leaf) = splitLast "." path
      if isJust (childOf ["asterisk"] node)
        then emitImport node path (Just "*")
        else emitImport node prefix (Just (leaf <> "|" <> leaf <> (if isStatic then "" else "")))
    (CSharp, "using_directive") -> do
      let targets = filter ((/= "name") . nField) (namedKids node)
          path = maybe "" t (listToMaybe (reverse targets))
      case field "name" node of
        Just alias | not (null targets) -> let (prefix, leaf) = splitLast "." path in emitImport node prefix (named (t alias) leaf)
        _ -> emitImport node (if null targets then maybe "" t (field "name" node) else path) (Just "*")
    (PHP, "namespace_use_declaration") -> do
      let prefix = maybe "" ((<> "\\") . t) (childOf ["namespace_name"] node)
          clauses = childrenOf ["namespace_use_clause"] node ++ maybe [] (childrenOf ["namespace_use_clause"]) (field "body" node)
      forM_ clauses $ \clause -> forM_ (listToMaybe (filter ((/= "alias") . nField) (namedKids clause))) $ \target -> do
        let (spec, leaf) = splitLast "\\" (T.dropWhile (== '\\') (prefix <> t target))
        emitImport clause spec (named (maybe leaf t (field "alias" clause)) leaf)
    (Haskell, "import") -> forM_ (t <$> field "module" node) $ \spec -> do
      let keywords = [nType kid | kid <- nKids node, not (nNamed kid)]
          alias = maybe spec t (field "alias" node)
          names = maybe [] (mapMaybe (importName t) . namedKids) (field "names" node)
      emitImport node spec (named alias "*")
      when ("qualified" `notElem` keywords) $
        if isJust (field "names" node) && "hiding" `notElem` keywords
          then forM_ names (\n -> emitImport node spec (named n n))
          else emitImport node spec (Just "*")
    (Perl, "use_statement") -> forM_ (t <$> field "module" node) $ \spec -> do
      let imported = concatMap (T.words . t) (filter ((== "string_content") . nType) (concatMap descendants (nKids node)))
      if spec `elem` ["parent", "base"]
        then pure ()
        else when (T.any (== ':') spec || T.any (`elem` ['A' .. 'Z']) spec) $ do
          emitImport node spec (named spec "*")
          forM_ (filter (/= "") imported) (\n -> emitImport node spec (named n n))
    (Perl, "require_expression") -> forM_ (listToMaybe (namedKids node)) $ \target ->
      emitImport node (fromMaybe (t target) (perlString env target)) (Just "*")
    (Bash, "command") | maybe False ((`elem` ["source", "."]) . t) (field "name" node) ->
      forM_ (field "argument" node) $ \argument -> emitImport node (T.dropAround (`elem` ("\"'" :: String)) (t argument)) (Just "*")
    (PowerShell, "command") -> do
      let name = T.toLower (maybe "" t (field "command_name" node))
          dotted = isJust (childOf ["command_invocation_operator"] node)
          arguments = maybe [] (map t . childrenOf ["generic_token"]) (field "command_elements" node)
      if dotted then forM_ (t <$> field "command_name" node) (\target -> emitImport node (unquote target) (Just "*"))
        else if name == "import-module" then forM_ (listToMaybe arguments) (\target -> emitImport node (unquote target) (Just "*"))
        else when (name == "using" && take 1 (map T.toLower arguments) == ["module"]) $
          forM_ (listToMaybe (drop 1 arguments)) (\target -> emitImport node (unquote target) (Just "*"))
    _ -> pure ()
  where
    unquote = T.dropAround (`elem` ("\"'" :: String))
    importName t item = case (childOf ["variable"] item, field "type" item) of
      (Just v, _) -> Just (t v)
      (_, Just ty) -> Just (t ty)
      _ -> Nothing

isJs :: Lang -> Bool
isJs lang = lang `elem` [JavaScript, TypeScript, TSX]

jsBinding :: Env -> Node -> [Text]
jsBinding env node = case nType node of
  "identifier" -> [t node <> "|default"]
  "namespace_import" -> [t kid <> "|*" | kid <- take 1 (childrenOf ["identifier"] node)]
  "named_imports" ->
    [ maybe original t (field "alias" s) <> "|" <> original
    | s <- childrenOf ["import_specifier"] node, Just original <- [t <$> field "name" s] ]
  _ -> []
  where t = textOf env

requireSpec :: Env -> Node -> Maybe Text
requireSpec env node
  | nType node == "await_expression" = listToMaybe (namedKids node) >>= requireSpec env
  | nType node == "call_expression"
  , Just callee <- field "function" node
  , nType callee == "import" || textOf env callee == "require"
  , Just arguments <- field "arguments" node = listToMaybe (namedKids arguments) >>= stringLiteral env
  | otherwise = Nothing

-- | @export default X@ and @module.exports = X@, kept as a marker edge so the
-- resolver can follow default imports.
exportEdges :: Node -> Extract ()
exportEdges node = do
  env <- ask
  let t = textOf env
      mark n = edgeFrom (moduleId (envPath env)) ReferencesObject n (Just "export:default") node
  when (isJs (envLang env)) $ case nType node of
    "export_statement" | any ((== "default") . nType) (nKids node) ->
      case (field "declaration" node >>= field "name", field "value" node) of
        (Just n, _) -> mark (t n)
        (_, Just v) | nType v == "identifier" -> mark (t v)
        _ -> pure ()
    "assignment_expression" | Just left <- field "left" node, t left == "module.exports" ->
      forM_ (field "right" node) $ \right -> when (nType right == "identifier") (mark (t right))
    _ -> pure ()

perlString :: Env -> Node -> Maybe Text
perlString env node = listToMaybe [textOf env part | part <- descendants node, nType part == "string_content"]

splitLast :: Text -> Text -> (Text, Text)
splitLast separator path =
  let (prefix, leaf) = T.breakOnEnd separator path
  in (T.dropEnd (T.length separator) prefix, leaf)

goPackageName :: Text -> Text
goPackageName spec = case reverse (T.splitOn "/" spec) of
  version : name : _ | T.isPrefixOf "v" version, T.all (`elem` ['0' .. '9']) (T.drop 1 version), T.length version > 1 -> name
  name : _ -> fst (T.breakOn ".v" name)
  [] -> spec

-- | Flatten a use-tree into (module path, binding) pairs.
rustUse :: Env -> [Text] -> Node -> [(Text, Text)]
rustUse env prefix node = case nType node of
  "scoped_use_list" -> maybe [] (concatMap (rustUse env (prefix ++ maybe [] segments (field "path" node))) . namedKids) (field "list" node)
  "use_list" -> concatMap (rustUse env prefix) (namedKids node)
  "use_as_clause" -> leaf (maybe [] segments (field "path" node)) (maybe "" t (field "alias" node))
  "use_wildcard" -> [(T.intercalate "::" (prefix ++ concatMap segments (namedKids node)), "*")]
  "self" | not (null prefix) -> leafOf prefix (last prefix)
  _ -> let parts = segments node in leaf parts (if null parts then "" else last parts)
  where
    t = textOf env
    segments = T.splitOn "::" . t
    leaf parts local
      | parts == ["self"] = leafOf prefix local
      | otherwise = leafOf (prefix ++ parts) local
    leafOf [] _ = []
    leafOf full local = [(T.intercalate "::" (init full), local <> "|" <> last full)]
