-- | Reachability questions: what depends on a symbol, and how one reaches another.
module Liston.Query.Impact (symbolImpact, dependents, findFlow) where

import Data.Aeson (Value, object, (.=))
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Liston.Core.Text
import Liston.Core.Types
import Liston.Query.Graph

-- | Breadth-first dependents: (distance, symbol, the edge that led there, all links trusted)
dependents :: Graph -> Int -> [GraphNode] -> [(Int, GraphNode, GraphEdge, Bool)]
dependents graph depth targets = go 1 (Set.fromList starts) [(s, True) | s <- starts]
  where
    starts = concat [nodeId t : [nodeId m | isContainer t, m <- membersOf graph t] | t <- targets]
    go level seen frontier
      | level > depth || null frontier = []
      | otherwise =
          let step = Map.elems (Map.fromListWith better
                [ (edgeSourceId e, (e, sure && trusted e))
                | (ident, sure) <- frontier, e <- incoming graph ident
                , edgeKind e /= Contains, edgeConfidence e /= Heuristic, Set.notMember (edgeSourceId e) seen ])
              found = [(n, e, sure) | (e, sure) <- step, Just n <- [sourceNode graph e]]
              seen' = Set.union seen (Set.fromList (map (edgeSourceId . fst) step))
          in [(level, n, e, sure) | (n, e, sure) <- sortOn (\(n, _, sure) -> (not sure, isTestPath (nodeFilePath n), nodeFilePath n, nodeStartLine n)) found]
             -- An importing module is affected, but not everything that imports it.
             ++ go (level + 1) seen' [(nodeId n, sure) | (n, e, sure) <- found, not (edgeKind e == Imports)]
    better new@(_, sureNew) old@(_, sureOld) = if sureNew && not sureOld then new else old

-- | Markdown or compact text, plus the JSON form.
symbolImpact :: Graph -> GraphNode -> Int -> Int -> Int -> (Bool -> Text, Value, [GraphNode])
symbolImpact graph target depth maxLines maxTokens = (render, json, [n | (_, n, _, _) <- shown])
  where
    found = dependents graph depth [target]
    row compact (level, n, e, sure)
      | compact = tshow level <> " " <> nodeQualifiedName n <> " " <> T.pack (edgeFilePath e) <> ":" <> tshow (edgeLine e) <> (if sure then "" else " ?")
      | otherwise = "- " <> T.replicate (level - 1) "  " <> "`" <> nodeQualifiedName n <> "` " <> describeEdge e <> " `" <> edgeTargetName e <> "` at " <> T.pack (edgeFilePath e) <> ":" <> tshow (edgeLine e)
    heading compact
      | compact = [nodeQualifiedName target <> " " <> location target <> " dependents=" <> tshow (length found)]
      | otherwise = ["## Impact of `" <> nodeQualifiedName target <> "`", kindLabel target <> " · " <> location target, "", summary, ""]
    files = Set.fromList [nodeFilePath n | (_, n, _, _) <- found]
    tests = length [() | (_, n, _, _) <- found, isTestPath (nodeFilePath n)]
    summary
      | null found = "Nothing indexed depends on it."
      | otherwise = tshow (length found) <> " dependents in " <> tshow (Set.size files) <> " files within depth " <> tshow depth <> " (" <> tshow tests <> " in tests)."
    shown = budgeted (maxTokens - 40) (take maxLines found)
    budgeted _ [] = []
    budgeted left (x : xs) | cost > left = []
                           | otherwise = x : budgeted (left - cost) xs
      where cost = estimateTokens (row False x) + 1
    omitted = length found - length shown
    render compact = T.unlines (heading compact ++ map (row compact) shown ++ [(if compact then "" else "- … ") <> tshow omitted <> " more; raise max_tokens or max_lines to see them" | omitted > 0])
    json = object
      [ "symbol" .= nodeQualifiedName target, "id" .= nodeId target, "file" .= nodeFilePath target, "line" .= nodeStartLine target
      , "depth" .= depth, "total_dependents" .= length found, "omitted" .= omitted
      , "dependents" .= [ object [ "symbol" .= nodeQualifiedName n, "id" .= nodeId n, "distance" .= level, "relation" .= tshow (edgeKind e), "file" .= edgeFilePath e
                                 , "line" .= edgeLine e, "confidence" .= tshow (edgeConfidence e), "certain_path" .= sure ] | (level, n, e, sure) <- shown ] ]

-- | Shortest path along calls and references. Links proven by scope or type are
-- tried first; only then links that rest on a unique name.
findFlow :: Graph -> GraphNode -> GraphNode -> Int -> (Text, Value, [GraphNode])
findFlow graph from to depth = case (search trusted, search ((/= Heuristic) . edgeConfidence)) of
  (Just path, _) -> answer path True
  (Nothing, Just path) -> answer path False
  _ -> (T.unlines (missing : reverseHint), object ["from" .= nodeQualifiedName from, "to" .= nodeQualifiedName to, "found" .= False, "max_depth" .= depth], [])
  where
    goals = Set.fromList (nodeId to : [nodeId m | isContainer to, m <- membersOf graph to])
    starts = nodeId from : [nodeId m | isContainer from, m <- membersOf graph from]
    missing = "No path from `" <> nodeQualifiedName from <> "` to `" <> nodeQualifiedName to <> "` within " <> tshow depth <> " steps."
    reverseHint = ["The opposite direction does exist: `" <> nodeQualifiedName to <> "` reaches `" <> nodeQualifiedName from <> "`." | isJust (searchFrom (nodeId to : [nodeId m | isContainer to, m <- membersOf graph to]) (Set.fromList starts) trusted)]
    search = searchFrom starts goals
    searchFrom begin end usable = go (0 :: Int) (Set.fromList begin) [(s, []) | s <- begin]
      where
        go level seen frontier
          | (_, path) : _ <- [hit | hit@(ident, _) <- frontier, Set.member ident end] = Just (reverse path)
          | level >= depth || null frontier = Nothing
          | otherwise =
              let step = Map.fromListWith (\_ first -> first)
                    [ (target, e : path)
                    | (ident, path) <- frontier, e <- outgoing graph ident, usable e
                    , edgeKind e `notElem` [Contains, Imports], Just target <- [edgeTargetId e], Set.notMember target seen ]
              in go (level + 1) (Set.union seen (Map.keysSet step)) (Map.toList step)
    answer path sure =
      let nodes = from : [n | e <- path, Just n <- [edgeTargetId e >>= node graph]]
          text = T.unlines $
            ["## `" <> nodeQualifiedName from <> "` → `" <> nodeQualifiedName to <> "`" <> (if sure then "" else " (probable)"), ""]
            ++ ["1. `" <> nodeQualifiedName from <> "` (" <> location from <> ")"]
            ++ [ tshow index <> ". " <> describeEdge e <> " `" <> maybe (edgeTargetName e) nodeQualifiedName target <> "` at " <> T.pack (edgeFilePath e) <> ":" <> tshow (edgeLine e) <> maybe "" (\t -> " — defined in " <> location t) target
               | (index, e) <- zip [2 :: Int ..] path, let target = edgeTargetId e >>= node graph ]
            ++ ["\nAt least one step is linked by a unique name only; check it before relying on it." | not sure]
          json = object [ "from" .= nodeQualifiedName from, "to" .= nodeQualifiedName to, "found" .= True, "certain" .= sure
                        , "steps" .= [ object ["relation" .= tshow (edgeKind e), "symbol" .= maybe (edgeTargetName e) nodeQualifiedName (edgeTargetId e >>= node graph), "file" .= edgeFilePath e, "line" .= edgeLine e, "confidence" .= tshow (edgeConfidence e)] | e <- path ] ]
      in (text, json, nodes)
