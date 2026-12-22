-- | Shared state and helpers for the AST extractors.
module Liston.Extract.Base
  ( Extracted(..)
  , emptyExtracted
  , Env(..)
  , Ctx(..)
  , Extract
  , runExtract
  , text
  , textOf
  , emitNode
  , emitEdge
  , edgeFrom
  , here
  , uniqueId
  , moduleId
  , makeNode
  , stringLiteral
  , stringLiterals
  , typeNameOf
  , typeNames
  , isTypeName
  ) where

import Control.Monad.State.Strict
import Control.Monad.Reader
import qualified Data.ByteString as BS
import Data.Char (isAlpha, isUpper)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Liston.Core.Text
import Liston.Core.Types
import Liston.Parser.TreeSitter

-- | Everything one file contributes to the graph.
data Extracted = Extracted
  { exNodes :: [GraphNode]
  , exEdges :: [GraphEdge]
  , exMessages :: [LocaleMessage]
  } deriving (Eq, Show)

emptyExtracted :: Extracted
emptyExtracted = Extracted [] [] []

data Env = Env
  { envLang :: Lang
  , envPath :: FilePath
  , envSource :: BS.ByteString
  }

-- | Lexical position while walking a file.
data Ctx = Ctx
  { cxOwner :: Text              -- ^ ID of the innermost declaration that owns references
  , cxClass :: Maybe Text        -- ^ qualified name of the enclosing type
  , cxClassId :: Text            -- ^ node ID that inheritance edges start from
  , cxQual :: Maybe Text         -- ^ qualified-name prefix for nested declarations
  , cxInCallable :: Bool
  , cxRoute :: Text              -- ^ URL prefix declared on the enclosing controller
  , cxLocals :: Map.Map Text (Maybe Text)  -- ^ local bindings and their declared type
  }

data Acc = Acc
  { accIds :: !(Map.Map Text Int)
  , accNodes :: [GraphNode]
  , accEdges :: [GraphEdge]
  }

type Extract = ReaderT Env (State Acc)

runExtract :: Env -> Extract () -> Extracted
runExtract env action =
  let acc = execState (runReaderT action env) (Acc Map.empty [] [])
  in Extracted (reverse (accNodes acc)) (reverse (accEdges acc)) []

text :: Node -> Extract Text
text node = asks (\env -> nodeText (envSource env) node)

textOf :: Env -> Node -> Text
textOf env = nodeText (envSource env)

emitNode :: GraphNode -> Extract ()
emitNode node = modify' (\acc -> acc { accNodes = node : accNodes acc })

emitEdge :: GraphEdge -> Extract ()
emitEdge edge = modify' (\acc -> acc { accEdges = edge : accEdges acc })

-- | An unresolved edge. Targets and confidence are assigned by the resolver.
edgeFrom :: Text -> RelationKind -> Text -> Maybe Text -> Node -> Extract ()
edgeFrom source kind target receiver node = do
  path <- asks envPath
  emitEdge GraphEdge
    { edgeSourceId = source
    , edgeTargetName = target
    , edgeTargetId = Nothing
    , edgeKind = kind
    , edgeFilePath = path
    , edgeLine = nRow node
    , edgeReceiver = receiver
    , edgeConfidence = Heuristic
    }

here :: Ctx -> RelationKind -> Text -> Maybe Text -> Node -> Extract ()
here ctx = edgeFrom (cxOwner ctx)

-- | IDs are @path::Qualified.name@; repeated names (overloads) get @~2@, @~3@…
-- They deliberately contain no line numbers, so unrelated edits keep them stable.
uniqueId :: Text -> Extract Text
uniqueId qualified = do
  path <- asks envPath
  let base = T.pack path <> "::" <> qualified
  seen <- gets (Map.findWithDefault 0 base . accIds)
  modify' (\acc -> acc { accIds = Map.insert base (seen + 1) (accIds acc) })
  pure (if seen == 0 then base else base <> "~" <> tshow (seen + 1))

moduleId :: FilePath -> Text
moduleId path = T.pack path <> "::module"

makeNode :: FilePath -> Text -> Text -> Text -> Text -> SymbolKind -> (Int, Int) -> Text -> Text -> GraphNode
makeNode path language ident name qualified kind (start, end) signature doc = GraphNode
  { nodeId = ident
  , nodeName = name
  , nodeQualifiedName = qualified
  , nodeKind = kind
  , nodeFilePath = path
  , nodeStartLine = start
  , nodeEndLine = max start end
  , nodeSignature = signature
  , nodeLanguage = language
  , nodeDocComment = doc
  }

-- | The value of a plain string literal; interpolated strings are dynamic.
stringLiteral :: Env -> Node -> Maybe Text
stringLiteral env node
  | nType node `elem` ["attribute_argument", "argument", "parenthesized_expression"] =
      case namedKids node of
        [only] -> stringLiteral env only
        _ -> Nothing
  | nType node `notElem` stringTypes = Nothing
  | any ((`elem` dynamicParts) . nType) (nKids node) = Nothing
  | otherwise =
      let raw = textOf env node
          body = T.dropAround (`elem` ("\"'`" :: String)) (T.dropWhile isAlpha raw)
      in if nType node == "template_string" && T.isInfixOf "${" raw then Nothing else Just body
  where
    stringTypes =
      [ "string", "string_literal", "interpreted_string_literal", "raw_string_literal", "encapsed_string"
      , "template_string", "verbatim_string_literal", "interpolated_string_literal", "raw_string"
      , "expandable_string_literal", "verbatim_string_characters" ]
    dynamicParts =
      ["interpolation", "template_substitution", "simple_expansion", "expansion", "variable_name", "scalar", "command_substitution"]

-- | All literals directly inside an argument list (one wrapper level deep).
stringLiterals :: Env -> Node -> [Text]
stringLiterals env node = [value | kid <- namedKids node, Just value <- [stringLiteral env kid]]

-- | The principal type named by an annotation, looking through pointers,
-- references and ownership wrappers.
typeNameOf :: Env -> Node -> Maybe Text
typeNameOf env = listToMaybe . filter (`notElem` wrappers) . typeNames env
  where wrappers = ["Box", "Arc", "Rc", "Option", "Optional", "RefCell", "Mutex", "RwLock", "Nullable", "Annotated", "Final"]

typeNames :: Env -> Node -> [Text]
typeNames env node
  | nType node `elem` ["type_identifier", "identifier", "name"] = [textOf env node | isTypeName (textOf env node)]
  | nType node == "string_content" = filter isTypeName (T.split (not . isIdentChar) (textOf env node))
  -- An imported module qualifies the type; the resolver needs to know which.
  | nType node `elem` ["qualified_type", "nested_type_identifier", "attribute"], T.all (\c -> isIdentChar c || c == '.') (textOf env node) = [textOf env node]
  -- Elsewhere only the last segment names the type.
  | nType node `elem` ["qualified_name", "scoped_type_identifier", "nested_type_identifier", "qualified_type", "scoped_identifier", "attribute"] =
      take 1 (reverse (concatMap (typeNames env) (nKids node)))
  | otherwise = concatMap (typeNames env) (nKids node)

isTypeName :: Text -> Bool
isTypeName name = maybe False (\(c, _) -> isUpper c || c == '_') (T.uncons name) && T.length name > 1
  || T.length name == 1 && T.all isUpper name
  || maybe False (isAlpha . fst) (T.uncons name) && T.any isUpper name
