-- | Walks a source file once and records declarations, documentation and every
-- statically visible reference. References keep their syntactic receiver; the
-- resolver decides what they point to once the whole project is known.
--
-- Receivers use a small vocabulary:
--
--   * nothing        — a bare name
--   * @self@, @super@, @self.field@
--   * @type:T@       — a value whose declared type is T
--   * @a.b@          — an identifier path (import, class or module)
--   * @?@            — an expression whose type is not known
module Liston.Extract.Code (extractCode) where

import Control.Monad (forM_, unless, when)
import Control.Monad.Reader (ask)
import qualified Data.ByteString as BS
import Data.Char (isUpper)
import Data.List (find)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, listToMaybe, mapMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Liston.Core.Text
import Liston.Core.Types
import Liston.Extract.Api
import Liston.Extract.Base
import Liston.Extract.Imports
import Liston.Extract.Serialization
import Liston.Parser.TreeSitter
import System.FilePath (takeBaseName)

data Scope
  = Leaf         -- ^ references inside belong to the declaration, nothing nests in it
  | TypeScope    -- ^ members are qualified by this name
  | CallScope    -- ^ a function body
  | SpaceScope   -- ^ a namespace-like container
  deriving (Eq)

data Decl = Decl
  { dKind :: SymbolKind
  , dName :: Text
  , dScope :: Scope
  , dNode :: Node            -- ^ subtree whose references belong to the declaration
  , dQual :: Maybe Text      -- ^ explicit owner, for methods declared outside their type
  }

extractCode :: Env -> Node -> Extracted
extractCode env root = tidy env (runExtract env (extractFile root))

extractFile :: Node -> Extract ()
extractFile root = do
  env <- ask
  let path = envPath env
      ident = moduleId path
      lang = envLang env
      base = T.pack (takeBaseName path)
      package = packageOf env root
      name = if lang == Haskell then fromMaybe base package else base
      lineCount = max 1 (BS.count 10 (envSource env))
      signature = maybe ("module " <> name) (packageWord lang <>) package
      ctx = Ctx ident Nothing ident Nothing False "" (Map.filter isJust (localsIn env (moduleStatements root)))
  emitNode (makeNode path (langName lang) ident name name ModuleSymbol (1, lineCount) signature (moduleDoc env root))
  walkKids ctx root
  where
    packageWord = \case
      Haskell -> "module "
      CSharp -> "namespace "
      PHP -> "namespace "
      _ -> "package "

packageOf :: Env -> Node -> Maybe Text
packageOf env root = case envLang env of
  Haskell -> t <$> (childOf ["header"] root >>= field "module")
  Java -> childOf ["package_declaration"] root >>= fmap t . childOf ["scoped_identifier", "identifier"]
  CSharp -> t <$> (childOf ["file_scoped_namespace_declaration", "namespace_declaration"] root >>= field "name")
  PHP -> t <$> (childOf ["namespace_definition"] root >>= field "name")
  Go -> childOf ["package_clause"] root >>= fmap t . childOf ["package_identifier"]
  Perl -> t <$> (childOf ["package_statement"] root >>= field "name")
  _ -> Nothing
  where t = textOf env

moduleDoc :: Env -> Node -> Text
moduleDoc env root = case envLang env of
  Python -> pythonDoc env root
  _ -> case takeWhile isComment (nKids root) of
    comments@(_ : _) | not (any (T.isInfixOf "icense") texts) -> cleanDoc (T.unlines (filter (not . T.isPrefixOf "#!") texts))
      where texts = map (textOf env) comments
    _ -> ""

-- Walking --------------------------------------------------------------------

-- | Visit children, attaching directly preceding comments and attributes to the
-- declaration that follows them.
walkKids :: Ctx -> Node -> Extract ()
walkKids ctx0 parent = go ctx0 [] 0 (nKids parent)
  where
    go _ _ _ [] = pure ()
    go ctx pending lastRow (kid : rest)
      | isComment kid =
          -- A comment on the same line as the previous code belongs to that code.
          let trailing = nRow kid == lastRow && lastRow > 0
              adjacent = null pending || nRow kid <= nEndRow (last pending) + 1
              pending' | trailing = []
                       | adjacent = pending ++ [kid]
                       | otherwise = [kid]
          in go ctx pending' (if trailing then lastRow else 0) rest
      | nType kid == "attribute_item" = go ctx (pending ++ [kid]) 0 rest
      | nType kid == "package_statement" = do
          ctx' <- openPackage ctx pending kid
          go ctx' [] (nEndRow kid) rest
      | not (nNamed kid) = go ctx pending lastRow rest
      | otherwise = do
          let near = if null pending || nRow kid <= nEndRow (last pending) + 1 then pending else []
          visit ctx near kid
          go ctx [] (nEndRow kid) rest

-- | A Perl package applies to the statements that follow it, or to its block.
openPackage :: Ctx -> [Node] -> Node -> Extract Ctx
openPackage ctx pending node = do
  env <- ask
  case field "name" node of
    Nothing -> pure ctx
    Just nameNode -> do
      let name = textOf env nameNode
      ident <- uniqueId name
      emitNode (makeNode (envPath env) "perl" ident name name PackageSymbol (nRow node, nEndRow node) ("package " <> name) (docFrom env pending))
      let inner = ctx { cxClass = Just name, cxClassId = ident, cxQual = Just name }
      if isJust (childOf ["block"] node) then walkKids inner node >> pure ctx else pure inner

visit :: Ctx -> [Node] -> Node -> Extract ()
visit ctx pending node = do
  env <- ask
  let lang = envLang env
  importEdges node
  exportEdges node
  case declarations env ctx node of
    [] | nType node `elem` transparent -> references ctx node >> mapM_ (visitInside) (nKids node)
       | lang == Rust, nType node == "impl_item" -> rustImpl ctx node
       | lang == Haskell, nType node == "signature", not (cxInCallable ctx), cxClass ctx == Nothing -> pure ()
       | nType node `elem` importNodes, lang /= Go || nType node == "package_clause" -> pure ()
       | nType node `elem` ["qualified_type", "nested_type_identifier"] -> references ctx node
       | otherwise -> references ctx node >> walkKids ctx node
    found -> forM_ found (declare ctx pending node)
  where
    -- Wrappers pass their documentation on to the wrapped declaration.
    transparent = ["export_statement", "decorated_definition", "lexical_declaration", "variable_declaration", "ambient_declaration", "type_declaration", "expression_statement"]
    visitInside kid
      | isComment kid || not (nNamed kid) = pure ()
      | nType kid == "decorator" = visit ctx [] kid
      | otherwise = visit ctx (pending ++ [node | nType node == "decorated_definition"]) kid
    importNodes =
      [ "import_statement", "import_from_statement", "import_declaration", "use_declaration", "using_directive"
      , "namespace_use_declaration", "import", "use_statement", "namespace_name", "package_declaration", "package_clause" ]

rustImpl :: Ctx -> Node -> Extract ()
rustImpl ctx node = do
  env <- ask
  let owner = field "type" node >>= typeNameOf env
      trait = field "trait" node >>= typeNameOf env
      path = T.pack (envPath env)
      source = maybe (cxOwner ctx) (\name -> path <> "::" <> name) owner
  forM_ trait $ \name -> edgeFrom source Implements name (Just "type") node
  forM_ (field "body" node) $ walkKids ctx { cxClass = owner, cxClassId = source, cxQual = owner }

declare :: Ctx -> [Node] -> Node -> Decl -> Extract ()
declare ctx pending outer decl = do
  env <- ask
  let lang = envLang env
      decorated = [n | n <- pending, nType n == "decorated_definition"]
      attributes = [n | n <- pending, nType n == "attribute_item"]
      comments = filter isComment pending
      owner = maybe (cxQual ctx) Just (dQual decl)
      separator = if lang == Perl then "::" else "."
      qualified = maybe (dName decl) (<> separator <> dName decl) owner
      firstRow = minimum (nRow outer : map nRow (decorated ++ attributes))
      body = listToMaybe (catMaybes [field "body" (dNode decl), childOf bodyTypes (dNode decl)])
      header = sliceTo env (listToMaybe (decorated ++ [outer])) (nStart <$> body)
      signature = clip 300 (squash (T.unwords (map (textOf env) attributes ++ [header])))
      inlineDoc = if lang == Python then pythonDoc env (dNode decl) else ""
      doc = if T.null inlineDoc then docFrom env comments else inlineDoc
  ident <- uniqueId qualified
  emitNode (makeNode (envPath env) (langName lang) ident (dName decl) qualified (dKind decl)
    (firstRow, nEndRow outer) signature doc)
  -- Containment makes "what does changing this type touch" answerable.
  when (isJust owner && dQual decl == Nothing && cxClassId ctx /= moduleId (envPath env)) $
    emitEdge (GraphEdge (cxClassId ctx) (dName decl) (Just ident) Contains (envPath env) (nRow outer) Nothing Exact)
  let inner = ctx { cxOwner = ident }
      node = dNode decl
  case dScope decl of
    Leaf -> do
      forM_ (fieldTypeOf env node) $ \name -> edgeFrom ident ReferencesObject name (Just "type:field") node
      references inner node
      walkKids inner node
    TypeScope -> do
      let scoped = inner { cxClass = Just qualified, cxClassId = ident, cxQual = Just qualified, cxLocals = Map.empty
                         , cxRoute = classRoute env (decorated ++ [outer]) }
      heritage scoped node
      serializationEdges qualified node attributes
      walkKids scoped node
    SpaceScope -> walkKids inner { cxQual = Just qualified, cxClassId = ident } node
    CallScope -> do
      let locals = localsIn env (concatMap callableParts (nKids node))
          scoped = inner { cxInCallable = True, cxLocals = Map.unions [Map.fromList (goReceiver env node), locals, cxLocals ctx], cxQual = Just qualified }
      serverEndpointEdges scoped (decorated ++ [outer])
      references scoped node
      walkKids scoped node
  where
    bodyTypes = ["compound_statement", "function_body", "script_block", "class_body", "block", "declaration_list", "match", "column_definitions", "create_query"]
    callableParts kid = [kid | nField kid /= "name"]

goReceiver :: Env -> Node -> [(Text, Maybe Text)]
goReceiver env node = maybe [] (concatMap (parameterBindings env) . namedKids) (field "receiver" node)

sliceTo :: Env -> Maybe Node -> Maybe Int -> Text
sliceTo _ Nothing _ = ""
sliceTo env (Just node) end = textOf env node { nEnd = maybe (nEnd node) (max (nStart node)) end }

-- Declarations ---------------------------------------------------------------

declarations :: Env -> Ctx -> Node -> [Decl]
declarations env ctx node = case envLang env of
  JavaScript -> js
  TypeScript -> js
  TSX -> js
  Python -> python
  Go -> go
  Rust -> rust
  Java -> java
  CSharp -> csharp
  PHP -> php
  Bash -> [simple FunctionSymbol CallScope | kind == "function_definition"]
  PowerShell -> powershell
  SQL -> sql
  Haskell -> haskell
  Perl -> [simple (if kind == "method_declaration_statement" then MethodSymbol else FunctionSymbol) CallScope
          | kind `elem` ["subroutine_declaration_statement", "method_declaration_statement"]]
  where
    kind = nType node
    t = textOf env
    nameOf n = maybe "" t (field "name" n)
    decl k name scope target = Decl k name scope target Nothing
    simple k scope = decl k (nameOf node) scope node
    inType = isJust (cxClass ctx)
    atTop = not (cxInCallable ctx)
    memberOr k = if inType && atTop then MethodSymbol else k
    keep = filter (not . T.null . dName)

    js = keep $ case kind of
      "class_declaration" -> [simple ClassSymbol TypeScope]
      "abstract_class_declaration" -> [simple ClassSymbol TypeScope]
      "interface_declaration" -> [simple InterfaceSymbol TypeScope]
      "enum_declaration" -> [simple EnumSymbol Leaf]
      "type_alias_declaration" -> [simple TypeSymbol Leaf]
      "internal_module" -> [simple ModuleSymbol SpaceScope]
      "function_declaration" -> [simple FunctionSymbol CallScope]
      "generator_function_declaration" -> [simple FunctionSymbol CallScope]
      "method_definition" -> [simple (memberOr FunctionSymbol) CallScope]
      "method_signature" -> [simple MethodSymbol Leaf]
      "abstract_method_signature" -> [simple MethodSymbol Leaf]
      "property_signature" | inType -> [simple FieldSymbol Leaf]
      _ | kind `elem` ["public_field_definition", "field_definition"] ->
            let name = maybe "" t (listToMaybe (fields "name" node ++ fields "property" node))
            in [decl (if isFunctionValue node then MethodSymbol else FieldSymbol) name (if isFunctionValue node then CallScope else Leaf) node]
        | kind == "variable_declarator", Just target <- field "name" node, nType target == "identifier" -> case field "value" node of
            Just value
              | Just body <- functionValue value -> [decl FunctionSymbol (t target) CallScope body]
              | nType value == "class" -> [decl ClassSymbol (t target) TypeScope value]
              | isJust (requireCall value) -> []
            _ -> [decl ConstantSymbol (t target) Leaf node | atTop]
        | kind == "pair", isFunctionValue node, Just key <- field "key" node, Just value <- field "value" node ->
            [decl FunctionSymbol (T.dropAround (`elem` ("'\"" :: String)) (t key)) CallScope value]
        | kind == "assignment_expression", Just left <- field "left" node, nType left == "member_expression"
        , Just body <- field "right" node >>= functionValue ->
            let parts = T.splitOn "." (t left)
            in case reverse parts of
                 name : "prototype" : owner : _ -> [Decl MethodSymbol name CallScope body (Just owner)]
                 name : _ | take 1 parts `elem` [["exports"], ["module"]] -> [decl FunctionSymbol name CallScope body]
                 _ -> []
        | otherwise -> []
    isFunctionValue n = isJust (field "value" n >>= functionValue)
    functionValue value
      | nType value `elem` ["arrow_function", "function_expression", "generator_function"] = Just value
      -- memo(() => …), forwardRef(…) and similar wrappers still define a function.
      | nType value == "call_expression", Just callee <- field "function" value
      , last (T.splitOn "." (t callee)) `elem` ["memo", "forwardRef", "useCallback", "debounce", "throttle", "asyncHandler"] =
          field "arguments" value >>= listToMaybe . namedKids >>= functionValue
      | otherwise = Nothing
    requireCall value
      | nType value == "call_expression" = field "function" value >>= \callee -> if t callee == "require" then Just () else Nothing
      | otherwise = Nothing

    python = keep $ case kind of
      "class_definition" -> [simple ClassSymbol TypeScope]
      "function_definition" -> [simple (memberOr FunctionSymbol) CallScope]
      "assignment" | Just left <- field "left" node ->
        if atTop
          then [ decl (if inType then FieldSymbol else ConstantSymbol) (t left) Leaf node | nType left == "identifier" ]
          else [ Decl FieldSymbol name Leaf node (cxClass ctx)
               | inType, target <- if nType left == "pattern_list" then namedKids left else [left]
               , nType target == "attribute", Just object <- [field "object" target], t object == "self"
               , Just name <- [t <$> field "attribute" target] ]
      _ -> []

    go = keep $ case kind of
      "function_declaration" -> [simple FunctionSymbol CallScope]
      "method_declaration" ->
        [Decl MethodSymbol (nameOf node) CallScope node (field "receiver" node >>= listToMaybe . goTypes)]
      "method_elem" -> [simple MethodSymbol Leaf]
      "type_spec" -> [case nType <$> field "type" node of
        Just "struct_type" -> simple StructSymbol TypeScope
        Just "interface_type" -> simple InterfaceSymbol TypeScope
        _ -> simple TypeSymbol Leaf]
      "type_alias" -> [simple TypeSymbol Leaf]
      "const_spec" | atTop -> [decl ConstantSymbol (t n) Leaf node | n <- fields "name" node, nNamed n]
      "var_spec" | atTop -> [decl ConstantSymbol (t n) Leaf node | n <- fields "name" node, nNamed n]
      "field_declaration" | inType -> [decl FieldSymbol (t n) Leaf node | n <- fields "name" node, nNamed n]
      _ -> []
    goTypes n = [t x | x <- descendants n, nType x == "type_identifier"]

    rust = keep $ case kind of
      "function_item" -> [simple (memberOr FunctionSymbol) CallScope]
      "function_signature_item" -> [simple (memberOr FunctionSymbol) Leaf]
      "struct_item" -> [simple StructSymbol TypeScope]
      "union_item" -> [simple StructSymbol TypeScope]
      "enum_item" -> [simple EnumSymbol TypeScope]
      "enum_variant" -> [simple ConstantSymbol Leaf]
      "trait_item" -> [simple TraitSymbol TypeScope]
      "type_item" -> [simple TypeSymbol Leaf]
      "const_item" -> [simple ConstantSymbol Leaf]
      "static_item" -> [simple ConstantSymbol Leaf]
      "field_declaration" -> [simple FieldSymbol Leaf]
      "macro_definition" -> [simple FunctionSymbol Leaf]
      "mod_item" | isJust (field "body" node) -> [simple ModuleSymbol SpaceScope]
      _ -> []

    java = keep $ case kind of
      "class_declaration" -> [simple ClassSymbol TypeScope]
      "record_declaration" -> [simple ClassSymbol TypeScope]
      "interface_declaration" -> [simple InterfaceSymbol TypeScope]
      "annotation_type_declaration" -> [simple InterfaceSymbol TypeScope]
      "enum_declaration" -> [simple EnumSymbol TypeScope]
      "enum_constant" -> [simple ConstantSymbol Leaf]
      "method_declaration" -> [simple MethodSymbol CallScope]
      "constructor_declaration" -> [simple MethodSymbol CallScope]
      "field_declaration" -> [decl FieldSymbol (nameOf d) Leaf node | d <- fields "declarator" node]
      "constant_declaration" -> [decl ConstantSymbol (nameOf d) Leaf node | d <- fields "declarator" node]
      _ -> []

    csharp = keep $ case kind of
      "class_declaration" -> [simple ClassSymbol TypeScope]
      "record_declaration" -> [simple ClassSymbol TypeScope]
      "interface_declaration" -> [simple InterfaceSymbol TypeScope]
      "struct_declaration" -> [simple StructSymbol TypeScope]
      "enum_declaration" -> [simple EnumSymbol TypeScope]
      "enum_member_declaration" -> [simple ConstantSymbol Leaf]
      "delegate_declaration" -> [simple TypeSymbol Leaf]
      "method_declaration" -> [simple MethodSymbol CallScope]
      "constructor_declaration" -> [simple MethodSymbol CallScope]
      "local_function_statement" -> [simple FunctionSymbol CallScope]
      "property_declaration" -> [simple FieldSymbol CallScope]
      _ | kind `elem` ["field_declaration", "event_field_declaration"] ->
            [ decl FieldSymbol (nameOf d) Leaf node
            | v <- childrenOf ["variable_declaration"] node, d <- childrenOf ["variable_declarator"] v ]
        | otherwise -> []

    php = keep $ case kind of
      "class_declaration" -> [simple ClassSymbol TypeScope]
      "interface_declaration" -> [simple InterfaceSymbol TypeScope]
      "trait_declaration" -> [simple TraitSymbol TypeScope]
      "enum_declaration" -> [simple EnumSymbol TypeScope]
      "enum_case" -> [simple ConstantSymbol Leaf]
      "function_definition" -> [simple FunctionSymbol CallScope]
      "method_declaration" -> [simple MethodSymbol CallScope]
      "property_declaration" -> [decl FieldSymbol (T.drop 1 (nameOf p)) Leaf node | p <- childrenOf ["property_element"] node]
      "property_promotion_parameter" -> [decl FieldSymbol (T.drop 1 (nameOf node)) Leaf node `owned` cxClass ctx]
      "const_declaration" -> [ decl ConstantSymbol (maybe "" t (childOf ["name"] c)) Leaf node | c <- childrenOf ["const_element"] node ]
      _ -> []
    owned d q = d { dQual = q }

    powershell = keep $ case kind of
      "function_statement" -> [decl FunctionSymbol (maybe "" t (childOf ["function_name"] node)) CallScope node]
      "class_statement" -> [decl ClassSymbol (maybe "" t (childOf ["simple_name"] node)) TypeScope node]
      "enum_statement" -> [decl EnumSymbol (maybe "" t (childOf ["simple_name"] node)) Leaf node]
      "class_method_definition" -> [decl MethodSymbol (maybe "" t (childOf ["simple_name"] node)) CallScope node]
      "class_property_definition" -> [decl FieldSymbol (maybe "" (T.drop 1 . t) (childOf ["variable"] node)) Leaf node]
      _ -> []

    sql = keep $ case kind of
      "create_table" -> [sqlDecl TableSymbol TypeScope]
      "create_view" -> [sqlDecl ViewSymbol CallScope]
      "create_materialized_view" -> [sqlDecl ViewSymbol CallScope]
      "create_function" -> [sqlDecl FunctionSymbol CallScope]
      "create_procedure" -> [sqlDecl ProcedureSymbol CallScope]
      "create_trigger" -> [sqlDecl TriggerSymbol CallScope]
      "create_sequence" -> [sqlDecl SequenceSymbol Leaf]
      "create_schema" -> [decl SchemaSymbol (maybe "" (sqlName . t) (childOf ["identifier"] node)) Leaf node]
      "create_index" -> [decl IndexSymbol (maybe "" (sqlName . t) (field "column" node)) CallScope node]
      "column_definition" | inType -> [decl ColumnSymbol (sqlName (nameOf node)) Leaf node]
      _ -> []
    sqlDecl k scope = decl k (maybe "" (sqlName . t) (childOf ["object_reference"] node)) scope node

    haskell = keep $ case kind of
      _ | cxInCallable ctx -> []
      "function" -> [simple (memberOr FunctionSymbol) CallScope]
      "bind" -> [simple (memberOr FunctionSymbol) CallScope]
      "signature" | inType, nField node == "declaration" -> [simple MethodSymbol Leaf]
      "data_type" -> [simple TypeSymbol TypeScope]
      "newtype" -> [simple TypeSymbol TypeScope]
      "type_synomym" -> [simple TypeSymbol Leaf]
      "type_synonym" -> [simple TypeSymbol Leaf]
      "class" -> [simple InterfaceSymbol TypeScope]
      "instance" -> [decl TypeClassInstanceSymbol (squash (T.unwords (nameOf node : maybe [] (pure . t) (field "patterns" node)))) TypeScope node]
      "field" | inType, Just f <- field "name" node -> [decl FieldSymbol (t f) Leaf node]
      _ | kind `elem` ["data_constructor", "newtype_constructor", "gadt_constructor"], Just name <- constructorName -> [decl ConstantSymbol (t name) Leaf node]
      _ -> []

    constructorName = listToMaybe [n | n <- descendants node, nType n == "constructor", nField n == "name"]

-- | Identifiers in SQL are compared without schema prefix or quoting.
sqlName :: Text -> Text
sqlName = T.dropAround (`elem` ("\"[]`" :: String)) . last . T.splitOn "."

-- | Declared type of a field, property, constant or constructed value.
fieldTypeOf :: Env -> Node -> Maybe Text
fieldTypeOf env node = listToMaybe (catMaybes
  [ field "type" node >>= typeNameOf env
  , childOf ["variable_declaration"] node >>= field "type" >>= typeNameOf env
  , field "value" node >>= constructedType env
  , field "right" node >>= constructedType env
  ])

-- Local bindings -------------------------------------------------------------

moduleStatements :: Node -> [Node]
moduleStatements root = [kid | kid <- concatMap unwrap (nKids root), nType kid `elem` ["lexical_declaration", "variable_declaration", "expression_statement", "var_declaration"]]
  where unwrap n = if nType n == "export_statement" then nKids n else [n]

-- | Names bound inside a callable, with their type when it is written down or
-- follows from a constructor. A bound name hides same-named declarations.
localsIn :: Env -> [Node] -> Map.Map Text (Maybe Text)
localsIn env = Map.fromListWith (\new old -> if isJust old then old else new) . concatMap collect
  where
    collect node = parameterBindings env node ++ variableBindings env node ++ concatMap collect (nKids node)

parameterBindings :: Env -> Node -> [(Text, Maybe Text)]
parameterBindings env node
  | nType node `elem` typedParameters =
      let target = listToMaybe (catMaybes [field "name" node, field "pattern" node, childOf ["identifier", "variable_name"] node])
          declared = field "type" node >>= typeNameOf env
          names = if envLang env == Go then map (textOf env) (filter nNamed (fields "name" node)) else maybe [] (bound env) target
      in [(name, declared) | name <- names]
  | nType node `elem` ["parameters", "formal_parameters", "lambda_parameters"] = [(textOf env kid, Nothing) | kid <- childrenOf ["identifier"] node]
  | nType node == "arrow_function", Just single <- field "parameter" node = [(textOf env single, Nothing)]
  | otherwise = []
  where
    typedParameters =
      [ "required_parameter", "optional_parameter", "typed_parameter", "typed_default_parameter", "default_parameter"
      , "parameter_declaration", "variadic_parameter_declaration", "formal_parameter", "spread_parameter", "parameter"
      , "simple_parameter", "property_promotion_parameter", "catch_formal_parameter" ]

bound :: Env -> Node -> [Text]
bound env node
  | nType node `elem` ["identifier", "variable_name", "shorthand_property_identifier_pattern", "scalar"] = [stripSigil (textOf env node)]
  | nType node == "pair_pattern" = maybe [] (bound env) (field "value" node)
  | nType node `elem` ["object_pattern", "array_pattern", "tuple_pattern", "pattern_list", "expression_list", "rest_pattern", "mut_pattern", "object_assignment_pattern", "assignment_pattern"] =
      concatMap (bound env) (namedKids node)
  | otherwise = []

stripSigil :: Text -> Text
stripSigil = T.dropWhile (== '$')

variableBindings :: Env -> Node -> [(Text, Maybe Text)]
variableBindings env node = case nType node of
  "variable_declarator"
    | isJust (field "value" node >>= functionLike) -> []
    | otherwise ->
        let annotated = field "type" node >>= typeNameOf env
            built = listToMaybe (catMaybes [field "value" node >>= constructedType env, listToMaybe (mapMaybe (constructedType env) (namedKids node))])
        in with (field "name" node) (maybe built Just annotated)
  "local_variable_declaration" -> [(n, Just ty) | Just ty <- [field "type" node >>= typeNameOf env, Nothing], ty /= "var", d <- fields "declarator" node, n <- maybe [] (bound env) (field "name" d)]
  "variable_declaration" -> [(n, Just ty) | Just ty <- [field "type" node >>= typeNameOf env], ty /= "var", d <- childrenOf ["variable_declarator"] node, n <- maybe [] (bound env) (field "name" d)]
  "short_var_declaration" -> zipBindings
  "var_spec" -> [(textOf env n, field "type" node >>= typeNameOf env) | n <- fields "name" node, nNamed n]
  "let_declaration" -> with (field "pattern" node) (listToMaybe (catMaybes [field "type" node >>= typeNameOf env, field "value" node >>= constructedType env]))
  "assignment" -> with (field "left" node) (listToMaybe (catMaybes [field "type" node >>= typeNameOf env, field "right" node >>= constructedType env]))
  "assignment_expression" | envLang env == PHP -> with (field "left" node) (field "right" node >>= constructedType env)
  "for_statement" -> with (field "left" node) Nothing
  "for_in_statement" -> with (field "left" node) Nothing
  "enhanced_for_statement" -> with (field "name" node) (field "type" node >>= typeNameOf env)
  "foreach_statement" -> maybe [] (\n -> [(textOf env n, field "type" node >>= typeNameOf env)]) (field "left" node)
  _ | envLang env == Haskell -> haskellBindings
  _ -> []
  where
    with target ty = [(name, ty) | name <- maybe [] (bound env) target]
    functionLike v = if nType v `elem` ["arrow_function", "function_expression"] then Just () else Nothing
    zipBindings = case (field "left" node, field "right" node) of
      (Just left, Just right)
        | length (namedKids left) == length (namedKids right) ->
            [(name, constructedType env value) | (target, value) <- zip (namedKids left) (namedKids right), name <- bound env target]
        | otherwise -> [(name, if index == (0 :: Int) then listToMaybe (namedKids right) >>= constructedType env else Nothing)
                       | (index, target) <- zip [0 ..] (namedKids left), name <- bound env target]
      _ -> []
    haskellBindings
      | nType node `elem` ["patterns"] || nField node == "pattern" = [(textOf env v, Nothing) | v <- descendants node, nType v == "variable"]
      | nType node `elem` ["bind", "function"], nField node == "decl" = [(textOf env v, Nothing) | Just v <- [field "name" node]]
      | otherwise = []

-- | The type produced by a constructor-like expression.
constructedType :: Env -> Node -> Maybe Text
constructedType env node = case nType node of
  "new_expression" -> t <$> field "constructor" node >>= simpleName
  "object_creation_expression" -> listToMaybe (catMaybes [field "type" node, childOf ["name", "qualified_name"] node]) >>= typeNameOf env
  "composite_literal" -> field "type" node >>= typeNameOf env
  "struct_expression" -> field "name" node >>= typeNameOf env
  "await_expression" -> listToMaybe (namedKids node) >>= constructedType env
  "await" -> listToMaybe (namedKids node) >>= constructedType env
  "unary_expression" -> field "operand" node >>= constructedType env
  "call" | Just callee <- field "function" node, dotted (t callee), Just _ <- capitalised (leafOf (t callee)) -> Just (t callee)
  "call_expression" | Just callee <- field "function" node -> case envLang env of
    -- Type::new() and NewType() are the constructor conventions of Rust and Go.
    Rust | nType callee == "scoped_identifier", Just name <- t <$> field "name" callee
         , name `elem` ["new", "default", "from", "with_capacity", "open", "connect", "build"] -> field "path" callee >>= typeNameOf env
    Go | dotted (t callee), Just ty <- T.stripPrefix "New" (leafOf (t callee)) >>= capitalised -> Just (T.dropEnd (T.length (leafOf (t callee))) (t callee) <> ty)
    _ -> Nothing
  _ -> Nothing
  where
    t = textOf env
    leafOf = last . T.splitOn "."
    dotted name = T.all (\c -> isIdentChar c || c == '.') name && T.count "." name <= 1
    simpleName name = if T.all isIdentChar name && not (T.null name) then Just name else Nothing
    capitalised name = if maybe False (isUpper . fst) (T.uncons name) then Just name else Nothing

-- References -----------------------------------------------------------------

references :: Ctx -> Node -> Extract ()
references ctx node = do
  env <- ask
  let t = textOf env
      lang = envLang env
      kind = nType node
      call name receiver = unless (T.null name) (here ctx Calls name receiver node)
      bare name
        -- A local variable hides project declarations with the same name.
        | Map.member name (cxLocals ctx) && not (lang `elem` [Bash, PowerShell, SQL, Perl]) = pure ()
        | otherwise = call name Nothing
      method object name = call name (Just (receiverOf env ctx object))
      calleeOf callee = case nType callee of
        "identifier" -> bare (t callee)
        "name" -> bare (t callee)
        "member_expression" -> member "object" "property" callee
        "attribute" -> member "object" "attribute" callee
        "selector_expression" -> member "operand" "field" callee
        "field_expression" -> member "value" "field" callee
        "member_access_expression" -> case field "expression" callee of
          Just object -> forM_ (field "name" callee) (method object . plainName env)
          Nothing -> forM_ (field "name" callee) (\n -> call (plainName env n) (Just (if any ((== "base") . nType) (nKids callee) then "super" else "self")))
        "scoped_identifier" -> forM_ ((,) <$> field "path" callee <*> field "name" callee) $ \(path, name) ->
          call (t name) (Just (rustPath ctx (t path)))
        "generic_function" -> forM_ (field "function" callee) calleeOf
        "generic_name" -> bare (plainName env callee)
        "conditional_access_expression" -> pure ()
        "qualified_name" -> let (_, leaf) = T.breakOnEnd "\\" (t callee) in call leaf Nothing
        "super" -> call "constructor" (Just "super")
        "parenthesized_expression" -> pure ()
        _ -> pure ()
      member objectField nameField callee =
        forM_ ((,) <$> field objectField callee <*> field nameField callee) $ \(object, name) -> method object (t name)
  case kind of
    "call_expression" -> forM_ (field "function" node) calleeOf >> clientCallEdges ctx node >> eventEdges ctx node >> stringKeyEdges ctx node
    "call" -> forM_ (field "function" node) calleeOf >> clientCallEdges ctx node >> eventEdges ctx node >> stringKeyEdges ctx node
    "invocation_expression" | lang == CSharp -> forM_ (field "function" node) calleeOf >> stringKeyEdges ctx node
                            | otherwise -> forM_ (childOf ["member_name"] node) $ \name -> forM_ (listToMaybe (namedKids node)) $ \object -> method object (t name)
    "new_expression" -> forM_ (field "constructor" node) (constructor env)
    "object_creation_expression" -> forM_ (listToMaybe (catMaybes [field "type" node, childOf ["name", "qualified_name"] node])) (constructor env)
    "composite_literal" -> pure ()
    "method_invocation" -> do
      forM_ (field "name" node) $ \name -> maybe (bare (t name)) (`method` t name) (field "object" node)
      clientCallEdges ctx node >> stringKeyEdges ctx node
    "function_call_expression" | lang == PHP -> forM_ (field "function" node) calleeOf >> stringKeyEdges ctx node
                               | otherwise -> forM_ (field "function" node) (perlCall . t)
    "ambiguous_function_call_expression" -> forM_ (field "function" node) (perlCall . t)
    "method_call_expression" -> forM_ ((,) <$> field "invocant" node <*> field "method" node) $ \(object, name) -> method object (t name)
    "member_call_expression" -> forM_ ((,) <$> field "object" node <*> field "name" node) $ \(object, name) -> method object (t name)
    "nullsafe_member_call_expression" -> forM_ ((,) <$> field "object" node <*> field "name" node) $ \(object, name) -> method object (t name)
    "scoped_call_expression" -> forM_ ((,) <$> field "scope" node <*> field "name" node) $ \(scope, name) -> method scope (t name)
    "macro_invocation" -> do
      forM_ (field "macro" node) (bare . t)
      -- Macro arguments are raw tokens: "name (" still reads as a call.
      forM_ (childOf ["token_tree"] node) (macroCalls env bare call)
    "command" | lang == Bash -> forM_ (field "name" node) $ \name -> unless (t name `elem` ["source", "."]) (bare (t name))
              | lang == PowerShell, Nothing <- childOf ["command_invocation_operator"] node ->
                  forM_ (field "command_name" node) $ \name -> unless (T.toLower (t name) `elem` ["import-module", "using"]) (bare (t name))
    "invocation" | lang == SQL -> forM_ (childOf ["object_reference"] node) (bare . sqlName . t)
    "object_reference" | lang == SQL, nField node /= "skip" -> sqlReference ctx node
    "use_statement" | lang == Perl -> pure ()
    "variable" | lang == Haskell, nField node == "variable" -> here ctx ReferencesObject (t node) (Just "value") node
               | lang == Haskell, nField node `notElem` ["name", "pattern", "bind", "id"] -> bare (t node)
    "qualified" | lang == Haskell -> forM_ ((,) <$> field "module" node <*> field "id" node) $ \(m, name) ->
      (if nType name == "variable" then call (t name) else \r -> here ctx ReferencesObject (t name) r node) (Just (T.dropWhileEnd (== '.') (t m)))
    "name" | lang == Haskell, nField node `notElem` ["name", "id"] -> reference "type" (t node)
    "constructor" | lang == Haskell, nField node `notElem` ["name", "id"] -> here ctx ReferencesObject (t node) (Just "value") node
    -- store.Store and ns.Thing: the qualifier is an import, not a type.
    "qualified_type" | lang == Go -> forM_ ((,) <$> field "package" node <*> field "name" node) $ \(m, name) -> here ctx ReferencesObject (t name) (Just (t m)) node
    "nested_type_identifier" -> forM_ ((,) <$> field "module" node <*> field "name" node) $ \(m, name) -> here ctx ReferencesObject (t name) (Just (t m)) node
    "type_identifier" | nField node /= "name" -> reference "type" (t node)
    "named_type" -> forM_ (typeNameOf env node) (reference "type")
    "identifier" -> valueReference env
    "shorthand_property_identifier" -> valueReference env
    "subscript_expression" -> subscript env "index"
    "subscript" -> subscript env "subscript"
    "index_expression" -> subscript env "index"
    "member_expression" | lang `elem` [JavaScript, TypeScript, TSX] -> environmentVariable env
    _ -> pure ()
  -- C# and Python write types as plain identifiers, so rely on the field name.
  when (nField node `elem` ["type", "returns", "return_type"] && lang `elem` [CSharp, Python]) $
    mapM_ (reference "type") (typeNames env node)
  where
    reference how name = case T.breakOnEnd "." name of
      ("", _) -> unless (Map.member name (cxLocals ctx)) (here ctx ReferencesObject name (Just how) node)
      (prefix, leaf) -> here ctx ReferencesObject leaf (Just (T.dropEnd 1 prefix)) node
    constructor env target = forM_ (typeNameOf env target) $ \name -> here ctx Calls name (Just "new") node
    perlCall name =
      let (prefix, leaf) = T.breakOnEnd "::" name
      in unless (T.null leaf) $ here ctx Calls leaf (if T.null prefix then Nothing else Just (T.dropEnd 2 prefix)) node
    -- Functions and classes passed around as values matter for renames.
    valueReference env
      | nField node `elem` ["name", "function", "field", "property", "attribute", "key", "label", "alias", "constructor", "type", "parameter", "path", "macro", "pattern"] = pure ()
      | Map.member (textOf env node) (cxLocals ctx) = pure ()
      | otherwise = here ctx ReferencesObject (textOf env node) (Just "value") node
    subscript env which =
      forM_ (listToMaybe (catMaybes [field which node >>= stringLiteral env, listToMaybe (stringLiterals env node)])) $ \key ->
        when (T.length key > 1) $ here ctx ReferencesDataKey key Nothing node
    environmentVariable env =
      forM_ ((,) <$> field "object" node <*> field "property" node) $ \(object, key) ->
        when (textOf env object `elem` ["process.env", "import.meta.env"]) $
          here ctx ReferencesDataKey (textOf env key) (Just "environment") node

macroCalls :: Env -> (Text -> Extract ()) -> (Text -> Maybe Text -> Extract ()) -> Node -> Extract ()
macroCalls env bare call tree = go (nKids tree)
  where
    t = textOf env
    go (dot : name : args : rest)
      | t dot == ".", nType name == "identifier", isArguments args = call (t name) (Just "?") >> macroCalls env bare call args >> go rest
    go (name : args : rest)
      | nType name == "identifier", isArguments args = bare (t name) >> macroCalls env bare call args >> go rest
    go (other : rest)
      | nType other == "token_tree" = macroCalls env bare call other >> go rest
      | otherwise = go rest
    go [] = pure ()
    isArguments n = nType n == "token_tree" && T.isPrefixOf "(" (t n)

plainName :: Env -> Node -> Text
plainName env node = case nType node of
  "generic_name" -> maybe "" (textOf env) (childOf ["identifier"] node)
  _ -> textOf env node

rustPath :: Ctx -> Text -> Text
rustPath ctx path
  | path == "Self" = "self"
  -- A module path, unlike the receivers self and super.
  | path `elem` ["self", "super"] = path <> "::"
  | Just (Just ty) <- Map.lookup path (cxLocals ctx) = "type:" <> ty
  | otherwise = path

receiverOf :: Env -> Ctx -> Node -> Text
receiverOf env ctx node
  | raw `elem` ["self", "this", "$this", "$self", "cls", "static", "Self", "__PACKAGE__"] = "self"
  | raw `elem` ["super", "super()", "parent", "base"] = "super"
  | Just ty <- constructedType env node = "type:" <> ty
  | Just ty <- parenthesised = "type:" <> ty
  | not simple = "?"
  | Just rest <- selfField = "self." <> rest
  | Just binding <- Map.lookup hd (cxLocals ctx) = case binding of
      Just ty | null tl -> "type:" <> ty
              | otherwise -> "type:" <> ty <> "." <> T.intercalate "." tl
      Nothing -> "?"
  | otherwise = raw
  where
    raw = T.replace "?." "." (T.replace "->" "." (textOf env node))
    normal = stripSigil raw
    parts = T.splitOn "." normal
    (hd, tl) = case parts of
      (p : ps) -> (p, ps)
      [] -> ("", [])
    simple = not (T.null raw) && T.all (\c -> isIdentChar c || c `elem` (".\\:" :: String)) raw
    selfField = listToMaybe (mapMaybe (`T.stripPrefix` normal) ["this.", "self."])
    parenthesised = case (nType node, namedKids node) of
      ("parenthesized_expression", [inner]) -> constructedType env inner
      _ -> Nothing

sqlReference :: Ctx -> Node -> Extract ()
sqlReference ctx node = do
  env <- ask
  let name = sqlName (textOf env node)
      self = snd (T.breakOnEnd "::" (cxOwner ctx))
  unless (name == self || T.null name) $
    here ctx (if isJust (cxClass ctx) then ForeignKey else ReferencesObject) name (Just "sql") node

-- | String keys handed to lookup functions: environment variables, i18n keys
-- and literal map lookups.
stringKeyEdges :: Ctx -> Node -> Extract ()
stringKeyEdges ctx node = do
  env <- ask
  let callee = fromMaybe "" (listToMaybe (catMaybes [textOf env <$> field "function" node, qualifiedMethod env]))
      leaf = T.takeWhileEnd isIdentChar callee
      first = field "arguments" node >>= listToMaybe . namedKids >>= stringLiteral env
      dynamicPrefix = field "arguments" node >>= listToMaybe . namedKids >>= \n ->
        if nType n == "template_string" then Just (T.dropWhile (== '`') (fst (T.breakOn "${" (textOf env n)))) else Nothing
  -- t(`errors.${code}`) uses every key below "errors."
  forM_ dynamicPrefix $ \prefix -> when (leaf `elem` translators && first == Nothing && not (T.null prefix)) $
    here ctx ReferencesLocaleKey (prefix <> "*") Nothing node
  forM_ first $ \key -> unless (T.null key) $
    if leaf `elem` ["getenv", "Getenv", "LookupEnv", "GetEnvironmentVariable", "env"] || callee == "os.environ.get"
      then here ctx ReferencesDataKey key (Just "environment") node
      else when (leaf `elem` translators && not (T.isInfixOf "/" key && not (T.any (== ' ') key))) $
        here ctx ReferencesLocaleKey key Nothing node
  where
    translators =
      ["t", "$t", "T", "tr", "Tr", "tc", "$tc", "_", "__", "gettext", "ngettext", "pgettext", "gettext_lazy", "_l", "i18n", "translate", "localize", "trans", "noticeT", "tr_n", "formatMessage"]
    qualifiedMethod env = do
      name <- textOf env <$> field "name" node
      pure (maybe name (\o -> textOf env o <> "." <> name) (field "object" node))

-- | Literal event names on emitters and listeners.
eventEdges :: Ctx -> Node -> Extract ()
eventEdges ctx node = do
  env <- ask
  let callee = field "function" node
      name = callee >>= \c -> listToMaybe (catMaybes [field "property" c, field "attribute" c])
      arguments = maybe [] namedKids (field "arguments" node)
      role = name >>= \n -> lookup (textOf env n) roles
  forM_ ((,) <$> role <*> (listToMaybe arguments >>= stringLiteral env)) $ \(how, event) ->
    unless (T.null event || T.isPrefixOf "/" event) $ do
      here ctx ReferencesObject event (Just ("event:" <> how)) node
      when (how == "subscribe") $ forM_ (listToMaybe (drop 1 arguments)) $ \handler -> case nType handler of
        "identifier" -> here ctx Calls (textOf env handler) (Just ("event:" <> event)) node
        _ | nType handler `elem` ["member_expression", "attribute"]
          , Just object <- field "object" handler
          , Just method <- listToMaybe (catMaybes [field "property" handler, field "attribute" handler])
          , receiverOf env ctx object == "self" -> here ctx Calls (textOf env method) (Just "self") node
        _ -> pure ()
  where
    roles =
      [ ("emit", "publish"), ("publish", "publish"), ("dispatch", "publish"), ("trigger", "publish")
      , ("on", "subscribe"), ("once", "subscribe"), ("subscribe", "subscribe"), ("addListener", "subscribe"), ("addEventListener", "subscribe") ]

-- | Superclasses, interfaces, traits, embedded structs and type classes.
heritage :: Ctx -> Node -> Extract ()
heritage ctx node = do
  env <- ask
  let link kind target = forM_ (typeOrName env target) $ \name ->
        unless (Just name == cxClass ctx) $ edgeFrom (cxClassId ctx) kind name (Just "type") target
      inside types = concatMap namedKids (childrenOf types node)
      list n = if nType n == "type_list" then namedKids n else [n]
  case envLang env of
    Python -> forM_ (maybe [] namedKids (field "superclasses" node)) $ \base -> unless (nType base == "keyword_argument") (link Inherits base)
    lang | lang `elem` [JavaScript, TypeScript, TSX] -> do
      forM_ (childrenOf ["class_heritage"] node) $ \h -> do
        mapM_ (link Inherits) (childrenOf ["identifier", "member_expression"] h)
        forM_ (childrenOf ["extends_clause"] h) $ mapM_ (link Inherits) . fields "value"
        forM_ (childrenOf ["implements_clause"] h) $ mapM_ (link Implements) . namedKids
      mapM_ (link Inherits) (inside ["extends_type_clause"])
    Java -> do
      mapM_ (link Inherits) (concatMap list (inside ["superclass", "extends_interfaces"]))
      mapM_ (link Implements) (concatMap list (inside ["super_interfaces"]))
    CSharp -> forM_ (inside ["base_list"]) $ \base ->
      -- C# syntax does not separate the two; the IName convention does.
      link (if maybe False looksLikeInterface (typeOrName env base) then Implements else Inherits) base
    PHP -> do
      mapM_ (link Inherits) (inside ["base_clause"])
      mapM_ (link Implements) (inside ["class_interface_clause"])
      forM_ (maybe [] (childrenOf ["use_declaration"]) (field "body" node)) $ mapM_ (link Inherits) . namedKids
    Rust -> forM_ (field "bounds" node) $ mapM_ (link Inherits) . namedKids
    Go -> forM_ (field "type" node) $ \body -> do
      forM_ (concatMap (childrenOf ["field_declaration"]) (childrenOf ["field_declaration_list"] body)) $ \f ->
        when (null (fields "name" f)) $ forM_ (field "type" f) (link Inherits)
      forM_ (childrenOf ["type_elem"] body) (link Inherits)
    Haskell | nType node == "instance" -> forM_ (field "name" node) (link Implements)
    PowerShell -> mapM_ (link Inherits) (childrenOf ["type_spec"] node)
    _ -> pure ()
  where
    looksLikeInterface name = T.length name > 1 && T.isPrefixOf "I" name && isUpper (T.index name 1)
    typeOrName env target = listToMaybe (catMaybes [typeNameOf env target, last' (T.splitOn "." (textOf env target))])
    last' parts = if null parts || T.null (last parts) then Nothing else Just (last parts)

-- Documentation --------------------------------------------------------------

isComment :: Node -> Bool
isComment node = nType node `elem` ["comment", "line_comment", "block_comment", "haddock", "marginalia"]

docFrom :: Env -> [Node] -> Text
docFrom env = cleanDoc . T.unlines . map (textOf env) . filter isComment

pythonDoc :: Env -> Node -> Text
pythonDoc env node = fromMaybe "" $ do
  let body = fromMaybe node (field "body" node)
  first <- find (not . isComment) (namedKids body)
  expression <- if nType first == "expression_statement" then listToMaybe (namedKids first) else Just first
  if nType expression == "string" then cleanDoc <$> stringLiteral env expression else Nothing

cleanDoc :: Text -> Text
cleanDoc = clip 600 . squash . T.unwords . map strip . T.lines
  where
    strip = T.dropWhileEnd (`elem` ("*/ -}" :: String)) . T.dropWhile (`elem` ("/*#-!|{^; " :: String)) . stripTags . T.strip
    stripTags line = foldr (\tag -> T.replace tag "") line ["<summary>", "</summary>", "<p>", "</p>"]

-- Post-processing ------------------------------------------------------------

-- | Merge what the grammar splits and drop references that cannot matter.
tidy :: Env -> Extracted -> Extracted
tidy env extracted = extracted { exNodes = nodes, exEdges = dedupe (filter relevant (map rename edges)) }
  where
    (nodes, rename) = if envLang env == Haskell then mergeClauses env (exNodes extracted) else (exNodes extracted, id)
    edges = exEdges extracted
    declared = Set.fromList (map nodeName nodes)
    imported = Set.fromList [fst (T.breakOn "|" binding) | e <- edges, edgeKind e == Imports, Just binding <- [edgeReceiver e]]
    openPackage' = envLang env `elem` [Go, Haskell, Java, CSharp]
    known name = openPackage' || Set.member name declared || Set.member name imported || Set.member "*" imported
    relevant edge = case edgeReceiver edge of
      Just "value" -> known (edgeTargetName edge)
      Just "type" -> edgeTargetName edge `notElem` ubiquitous
      Just "type:field" -> edgeTargetName edge `notElem` ubiquitous
      _ -> True
    ubiquitous = ["String", "Integer", "Boolean", "Object", "List", "Map", "Set", "Array", "Promise", "Record", "Vec", "Result", "Task", "Int", "Bool", "Text", "IO", "Maybe", "Either", "Some", "None", "Ok", "Err", "Self", "Any", "Dict"]
    dedupe = go Set.empty
    go _ [] = []
    go seen (e : es)
      | Set.member key seen = go seen es
      | otherwise = e : go (Set.insert key seen) es
      -- Every line is kept, because a rename has to touch every line.
      where key = (edgeSourceId e, edgeTargetName e, edgeKind e, edgeReceiver e, edgeLine e, edgeTargetId e)

-- | Haskell clauses of one function are separate syntax nodes, and its type
-- signature is another. The graph shows a single declaration.
mergeClauses :: Env -> [GraphNode] -> ([GraphNode], GraphEdge -> GraphEdge)
mergeClauses env nodes = (map finish (go nodes), \e -> e { edgeSourceId = canonical (edgeSourceId e), edgeTargetId = canonical <$> edgeTargetId e })
  where
    canonical = fst . T.breakOn "~"
    mergeable node = nodeKind node `elem` [FunctionSymbol, MethodSymbol]
    go (a : b : rest)
      | mergeable a, mergeable b, canonical (nodeId a) == canonical (nodeId b) =
          go (a { nodeEndLine = max (nodeEndLine a) (nodeEndLine b), nodeDocComment = if T.null (nodeDocComment a) then nodeDocComment b else nodeDocComment a } : rest)
    go (a : rest) = a : go rest
    go [] = []
    sourceLines = zip [1 ..] (T.lines (textOf env (Node "" "" 0 (BS.length (envSource env)) 1 1 True [])))
    signatures = Map.fromListWith (\_ old -> old)
      [ (T.strip name, (row, squash line))
      | (row, line) <- sourceLines, not (T.isPrefixOf " " line)
      , let (names, rest) = T.breakOn "::" line, not (T.null rest), not (T.isPrefixOf "--" line)
      , name <- T.splitOn "," names ]
    docsAbove row = T.unlines (map snd (reverse (takeWhile (T.isPrefixOf "--" . snd) (reverse (take (row - 1) sourceLines)))))
    finish node
      | nodeKind node == FunctionSymbol, Just (row, line) <- Map.lookup (nodeName node) signatures, row <= nodeStartLine node =
          node { nodeStartLine = row, nodeSignature = clip 300 (T.stripEnd (line <> continuation row (nodeStartLine node)))
               , nodeDocComment = if T.null (nodeDocComment node) then cleanDoc (docsAbove row) else nodeDocComment node }
      | otherwise = node
    continuation from to = T.concat [" " <> squash l | (row, l) <- take (to - from - 1) (drop from sourceLines), T.isPrefixOf " " l, row < to]
