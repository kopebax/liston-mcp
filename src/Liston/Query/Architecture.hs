-- | A map of the project for someone who has not seen it.
module Liston.Query.Architecture (architectureMap) where

import Data.Graph (SCC(..), stronglyConnComp)
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Ord (Down(..))
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Liston.Core.Text
import Liston.Core.Types
import Liston.Query.Graph
import System.FilePath (joinPath, splitDirectories, takeDirectory)

architectureMap :: Graph -> Int -> Text
architectureMap graph topN = T.unlines $
  [ "## Architecture map", ""
  , tshow (Map.size (gByFile graph)) <> " files, " <> tshow (length code) <> " declarations. Languages: "
      <> T.intercalate ", " [l <> " " <> tshow c | (l, c) <- count [nodeLanguage n | n <- nodes, isModule n]] <> ".", "" ]
  ++ part "Areas" [ "- `" <> area' <> "` — " <> tshow files <> " files, " <> tshow symbols <> " declarations" <> dependsOn area' | (area', (files, symbols)) <- take topN areas ]
  ++ part "Most depended-on symbols" [ "- `" <> nodeQualifiedName n <> "` — " <> kindLabel n <> ", used by " <> tshow uses <> ", " <> location n <> doc n | (n, uses) <- take topN hubs ]
  ++ part "Widest coordinators" [ "- `" <> nodeQualifiedName n <> "` — uses " <> tshow uses <> " project symbols, " <> location n | (n, uses) <- take (topN `div` 2 + 1) coordinators, uses > 3 ]
  ++ part "HTTP endpoints" (capped [ "- " <> edgeTargetName e <> " → `" <> maybe "?" nodeQualifiedName (sourceNode graph e) <> "` (" <> T.pack (edgeFilePath e) <> ":" <> tshow (edgeLine e) <> ")" | e <- gEdges graph, edgeReceiver e == Just "api:server" ])
  ++ part "Import cycles between files" (capped [ "- " <> T.intercalate " ↔ " (map T.pack (take 6 files)) | CyclicSCC files <- cycles, length files > 1 ])
  where
    nodes = Map.elems (gNodes graph)
    isModule n = nodeKind n `elem` [ModuleSymbol, FileSymbol]
    code = [n | n <- nodes, not (isModule n), nodeKind n `notElem` [DataKeySymbol, FieldSymbol, ColumnSymbol]]
    production n = not (isTestPath (nodeFilePath n))
    count xs = sortOn (Down . snd) (Map.toList (Map.fromListWith (+) [(x, 1 :: Int) | x <- xs]))
    capped rows = take topN rows ++ ["- … " <> tshow (length rows - topN) <> " more" | length rows > topN]
    part _ [] = []
    part title rows = ["### " <> title] ++ rows ++ [""]
    doc n = if T.null (nodeDocComment n) then "" else " — " <> clip 90 (nodeDocComment n)

    area path = case splitDirectories (takeDirectory path) of
      ["."] -> "."
      parts -> T.pack (joinPath (take 3 parts))
    areas = sortOn (Down . snd . snd) (Map.toList (Map.fromListWith (\(a, b) (c, d) -> (a + c, b + d))
      ([(area (nodeFilePath n), (1 :: Int, 0 :: Int)) | n <- nodes, isModule n] ++ [(area (nodeFilePath n), (0, 1)) | n <- code])))
    crossings = Map.fromListWith (Map.unionWith (+))
      [ (from, Map.singleton to (1 :: Int))
      | e <- gEdges graph, trusted e, edgeKind e /= Contains, Just target <- [edgeTargetId e >>= node graph]
      , let from = area (edgeFilePath e); to = area (nodeFilePath target), from /= to ]
    dependsOn name = case sortOn (Down . snd) (Map.toList (Map.findWithDefault Map.empty name crossings)) of
      [] -> ""
      targets -> "; depends on " <> T.intercalate ", " ["`" <> t <> "`" | (t, _) <- take 4 targets]

    hubs = sortOn (\(n, uses) -> (Down uses, nodeId n))
      [ (n, uses) | n <- code, production n
      , let uses = Set.size (Set.fromList [edgeSourceId e | e <- incoming graph (nodeId n), edgeKind e `notElem` [Contains, Imports], edgeConfidence e /= Heuristic]), uses > 1 ]
    coordinators = sortOn (\(n, uses) -> (Down uses, nodeId n))
      [ (n, Set.size (Set.fromList [t | e <- outgoing graph (nodeId n), edgeKind e == Calls, trusted e, Just t <- [edgeTargetId e]])) | n <- code, production n, nodeKind n `elem` [FunctionSymbol, MethodSymbol] ]
    imports = Map.fromListWith Set.union [(edgeFilePath e, Set.singleton (nodeFilePath t)) | e <- gEdges graph, edgeKind e == Imports, Just t <- [edgeTargetId e >>= node graph], nodeFilePath t /= edgeFilePath e, nodeLanguage t `notElem` ["go", "java", "csharp"]]
    cycles = stronglyConnComp [(path, path, Set.toList targets) | (path, targets) <- Map.toList imports]
