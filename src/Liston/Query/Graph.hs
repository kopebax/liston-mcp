-- | An immutable, indexed view of the project graph.
module Liston.Query.Graph
  ( Graph(..)
  , buildGraph
  , Lookup(..)
  , lookupSymbol
  , node
  , outgoing
  , incoming
  , sourceNode
  , isContainer
  , isTestPath
  , location
  , kindLabel
  , ambiguous
  , notFound
  , membersOf
  , describeEdge
  , trusted
  ) where

import Data.Char (isDigit)
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Liston.Core.Text
import Liston.Core.Types

data Graph = Graph
  { gNodes :: Map.Map Text GraphNode
  , gEdges :: [GraphEdge]                       -- ^ as stored, without derived links
  , gOut :: Map.Map Text [GraphEdge]
  , gIn :: Map.Map Text [GraphEdge]
  , gByName :: Map.Map Text [GraphNode]
  , gByFile :: Map.Map FilePath [GraphNode]
  , gUnresolved :: Map.Map Text [GraphEdge]     -- ^ by target name
  , gMessages :: [LocaleMessage]
  }

buildGraph :: [GraphNode] -> [GraphEdge] -> [LocaleMessage] -> Graph
buildGraph nodes edges messages = Graph
  { gNodes = byId
  , gEdges = edges
  , gOut = Map.fromListWith (flip (++)) [(edgeSourceId e, [e]) | e <- linked]
  , gIn = Map.fromListWith (flip (++)) [(target, [e]) | e <- linked, Just target <- [edgeTargetId e]]
  , gByName = Map.fromListWith (flip (++)) [(nodeName n, [n]) | n <- nodes]
  , gByFile = Map.fromListWith (flip (++)) [(nodeFilePath n, [n]) | n <- nodes]
  , gUnresolved = Map.fromListWith (flip (++)) [(edgeTargetName e, [e]) | e <- edges, not (isJust (edgeTargetId e))]
  , gMessages = messages
  }
  where
    byId = Map.fromList [(nodeId n, n) | n <- nodes]
    linked = edges ++ derivedEdges byId edges

-- | Connections that no single reference states: a publisher reaches the
-- subscribers of its event, a client reaches the handler of its endpoint, and a
-- call to an interface method reaches the implementations.
derivedEdges :: Map.Map Text GraphNode -> [GraphEdge] -> [GraphEdge]
derivedEdges byId edges = pair "event:publish" "event:subscribe" "event" ++ endpoints ++ overrides
  where
    tagged tag = [e | e <- edges, edgeReceiver e == Just tag]
    link from to how confidence = from { edgeTargetId = Just (edgeSourceId to), edgeKind = Calls, edgeReceiver = Just how, edgeConfidence = confidence
                                       , edgeTargetName = maybe (edgeTargetName from) nodeName (Map.lookup (edgeSourceId to) byId) }
    pair sources targets label =
      let receivers = Map.fromListWith (flip (++)) [(edgeTargetName e, [e]) | e <- tagged targets]
      in [ link from to ("via " <> label <> " " <> edgeTargetName from) NameOnly
         | from <- tagged sources, edgeTargetName from `notElem` commonEvents
         , to <- take 20 (Map.findWithDefault [] (edgeTargetName from) receivers), edgeSourceId to /= edgeSourceId from ]
    commonEvents = ["error", "close", "end", "data", "message", "open", "exit", "click", "change", "input", "submit", "connect", "disconnect"]
    servers = Map.fromListWith (flip (++)) [(snd (T.breakOn " " (edgeTargetName e)), [e]) | e <- tagged "api:server"]
    endpoints =
      [ link from to ("via " <> edgeTargetName from) NameOnly
      | from <- tagged "api:client"
      , let (method, path) = T.breakOn " " (edgeTargetName from)
      , to <- Map.findWithDefault [] path servers
      , let serverMethod = fst (T.breakOn " " (edgeTargetName to)), serverMethod == method || "ANY" `elem` [serverMethod, method]
      , edgeSourceId to /= edgeSourceId from ]
    contained = Map.fromListWith (++) [(edgeSourceId e, [n]) | e <- edges, edgeKind e == Contains, Just t <- [edgeTargetId e], Just n <- [Map.lookup t byId], nodeKind n == MethodSymbol]
    overrides =
      [ GraphEdge (nodeId base) (nodeName implementation) (Just (nodeId implementation)) Calls (nodeFilePath implementation) (nodeStartLine implementation) (Just "via override") Scoped
      | e <- edges, edgeKind e `elem` [Inherits, Implements], Just super <- [edgeTargetId e]
      , base <- Map.findWithDefault [] super contained
      , implementation <- Map.findWithDefault [] (edgeSourceId e) contained
      , nodeName base == nodeName implementation, nodeName base `notElem` ["constructor", "__init__", "__construct"] ]

node :: Graph -> Text -> Maybe GraphNode
node graph ident = Map.lookup ident (gNodes graph)

outgoing, incoming :: Graph -> Text -> [GraphEdge]
outgoing graph ident = Map.findWithDefault [] ident (gOut graph)
incoming graph ident = Map.findWithDefault [] ident (gIn graph)

sourceNode :: Graph -> GraphEdge -> Maybe GraphNode
sourceNode graph = node graph . edgeSourceId

isContainer :: GraphNode -> Bool
isContainer n = nodeKind n `elem` [ClassSymbol, InterfaceSymbol, StructSymbol, TraitSymbol, EnumSymbol, TypeSymbol, PackageSymbol, TypeClassInstanceSymbol, TableSymbol]

membersOf :: Graph -> GraphNode -> [GraphNode]
membersOf graph owner = mapMaybe (\e -> edgeTargetId e >>= node graph) [e | e <- outgoing graph (nodeId owner), edgeKind e == Contains]

-- | Good enough to follow automatically.
trusted :: GraphEdge -> Bool
trusted e = edgeConfidence e `elem` [Exact, Scoped]

-- Lookup ---------------------------------------------------------------------

data Lookup = Found GraphNode | Ambiguous [GraphNode] | Missing [GraphNode]

-- | Accepts a node ID, @path:line@, @path::Name@, a qualified name or a name.
lookupSymbol :: Graph -> Text -> Lookup
lookupSymbol graph raw
  | Just n <- node graph name = Found n
  | Just n <- atLine = Found n
  | otherwise = case candidates of
      [] -> Missing suggestions
      found -> case prominent found of
        [n] -> Found n
        several -> Ambiguous several
  where
    name = T.strip raw
    atLine = case T.breakOnEnd ":" name of
      (prefix, row) | not (T.null prefix), not (T.null row), T.all isDigit row
                    , Just nodes <- Map.lookup (T.unpack (T.dropEnd 1 prefix)) (gByFile graph) ->
        let line = read (T.unpack row)
            covering = [n | n <- nodes, nodeStartLine n <= line, nodeEndLine n >= line]
        in case sortOn (\n -> nodeEndLine n - nodeStartLine n) covering of
             n : _ -> Just n
             [] -> Nothing
      _ -> Nothing
    leaf = T.takeWhileEnd isIdentChar name
    named = Map.findWithDefault [] leaf (gByName graph)
    -- "Foo::bar", "Foo#bar" and "Foo->bar" all mean the member bar of Foo.
    dotted = T.replace "->" "." (T.replace "#" "." (T.replace "::" "." name))
    matches n = let q = T.replace "::" "." (nodeQualifiedName n) in q == dotted || T.isSuffixOf ("." <> dotted) q
      || (T.isInfixOf "::" name && T.isSuffixOf name (nodeId n))
    candidates
      | leaf == name = named
      | otherwise = if null exact then filter matches (Map.findWithDefault [] name (gByName graph)) else exact
      where exact = filter matches named
    prominent found = case filter (rank 0) found of
      [] -> case filter (rank 1) found of { [] -> found; some -> some }
      some -> some
    rank :: Int -> GraphNode -> Bool
    rank 0 n = nodeKind n `elem` [FunctionSymbol, MethodSymbol, ClassSymbol, InterfaceSymbol, StructSymbol, EnumSymbol, TraitSymbol, TypeSymbol, TableSymbol, ViewSymbol, ProcedureSymbol]
               && nodeQualifiedName n /= "module"
    rank _ n = nodeKind n `notElem` [ModuleSymbol, DataKeySymbol, FileSymbol]
    suggestions =
      let wanted = T.toLower leaf
      in take 8 (sortOn (T.length . nodeName) [n | (key, ns) <- Map.toList (gByName graph), T.length wanted >= 3, T.isInfixOf wanted (T.toLower key) || T.isInfixOf (T.toLower key) wanted && T.length key > 4, n <- take 2 ns, nodeKind n /= DataKeySymbol])

ambiguous :: Text -> [GraphNode] -> Text
ambiguous name found = T.unlines $
  ["`" <> name <> "` matches " <> tshow (length found) <> " symbols. Repeat the call with one of these IDs:", ""]
  ++ ["- `" <> nodeId n <> "` (" <> kindLabel n <> ", " <> location n <> ")" | n <- take 20 found]
  ++ ["- … " <> tshow (length found - 20) <> " more" | length found > 20]

notFound :: Text -> [GraphNode] -> Text
notFound name suggestions = T.unlines $
  ["No indexed symbol is named `" <> name <> "`."]
  ++ (if null suggestions then ["Try `search_symbols` with part of the name."] else "Similar names:" : ["- `" <> nodeQualifiedName n <> "` (" <> location n <> ")" | n <- suggestions])

location :: GraphNode -> Text
location n = T.pack (nodeFilePath n) <> ":" <> tshow (nodeStartLine n) <> (if nodeEndLine n > nodeStartLine n then "-" <> tshow (nodeEndLine n) else "")

kindLabel :: GraphNode -> Text
kindLabel n = case nodeKind n of
  DataKeySymbol -> "data key"
  TypeClassInstanceSymbol -> "instance"
  LocaleMessageSymbol -> "locale message"
  kind -> T.toLower (fromMaybe (tshow kind) (T.stripSuffix "Symbol" (tshow kind)))

describeEdge :: GraphEdge -> Text
describeEdge e = relation <> note
  where
    relation = case edgeKind e of
      Calls | edgeReceiver e == Just "new" -> "instantiates"
            | otherwise -> "calls"
      Imports -> "imports"
      Inherits -> "inherits from"
      Implements -> "implements"
      ReferencesObject -> "references"
      ForeignKey -> "has a foreign key to"
      Contains -> "contains"
      ReferencesDataKey -> "reads key"
      DefinesDataKey -> "defines key"
      ReferencesLocaleKey -> "uses translation"
      other -> tshow other
    note = maybe "" (" " <>) (edgeReceiver e >>= \r -> if T.isPrefixOf "via " r then Just r else Nothing)
      <> (case edgeConfidence e of { NameOnly -> " (probable, by name)"; Heuristic -> " (possible)"; _ -> "" })
