-- | Which tests exercise a symbol.
module Liston.Query.Tests (testsFor, testsReaching) where

import qualified Data.Map.Strict as Map
import Data.List (sortOn)

import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Liston.Core.Text
import Liston.Core.Types
import Liston.Query.Graph
import System.FilePath (takeBaseName)

-- | Test declarations with the reason they were chosen, strongest first.
testsReaching :: Graph -> GraphNode -> [(GraphNode, Text)]
testsReaching graph target = sortOn rank (Map.elems found)
  where
    starts = nodeId target : [nodeId m | isContainer target, m <- membersOf graph target]
    reached = walk (1 :: Int) (Set.fromList starts) [(s, [], True) | s <- starts]
    found = Map.fromListWith (\_ first -> first)
      [ (nodeId n, (n, reason depth path sure)) | (depth, n, path, sure) <- reached, isTestPath (nodeFilePath n) ]
    rank (n, why) = (T.isInfixOf "probable" why, T.length why, nodeFilePath n, nodeStartLine n)
    walk depth seen frontier
      | depth > 5 || null frontier = []
      | otherwise =
          let next = Map.toList (Map.fromListWith (\_ first -> first)
                [ (edgeSourceId e, (path, sure && trusted e))
                | (ident, path, sure) <- frontier, e <- incoming graph ident
                , edgeKind e `elem` [Calls, ReferencesObject, Inherits, Implements] || (edgeKind e == Imports && depth == 1)
                , edgeConfidence e /= Heuristic, Set.notMember (edgeSourceId e) seen ])
              nodes = [(n, path, sure) | (ident, (path, sure)) <- next, Just n <- [node graph ident]]
          in [(depth, n, path, sure) | (n, path, sure) <- nodes]
             ++ walk (depth + 1) (Set.union seen (Set.fromList (map fst next)))
                  [(nodeId n, path ++ [nodeName n], sure) | (n, path, sure) <- nodes, not (isTestPath (nodeFilePath n)), nodeKind n /= ModuleSymbol]
    reason depth path sure = (if depth == 1 then " — direct use" else " — through " <> T.intercalate " → " (reverse path)) <> (if sure then "" else " (probable)")

testsFor :: Graph -> GraphNode -> Text
testsFor graph target
  | null reached && null byName = T.unlines
      [ "## Tests for `" <> nodeQualifiedName target <> "`", "", "No test reaches this symbol through indexed references."
      , "Tests that go through HTTP, reflection or a framework runner are not visible here." ]
  | otherwise = T.unlines $
      ["## Tests for `" <> nodeQualifiedName target <> "`", ""]
      ++ ["- `" <> nodeQualifiedName n <> "` (" <> location n <> ")" <> why | (n, why) <- take 40 reached]
      ++ ["- … " <> tshow (length reached - 40) <> " more" | length reached > 40]
      ++ (if null byName then [] else "" : "Matched by file name only:" : ["- " <> T.pack p | p <- take 10 byName])
      ++ (if null files then [] else ["", "Test files: " <> T.intercalate ", " (map T.pack (take 20 files))])
  where
    reached = testsReaching graph target
    files = Set.toList (Set.fromList (map (nodeFilePath . fst) reached))
    base = T.toLower (T.pack (takeBaseName (nodeFilePath target)))
    byName = [ p | p <- Map.keys (gByFile graph), isTestPath p, p `notElem` files, T.length base > 2, base `notElem` ["index", "main", "mod", "lib"], stem p == base ]
    stem p = foldr strip (T.toLower (T.pack (takeBaseName p))) ["test_", "_test", ".test", "_spec", ".spec", "tests", "test", "spec"]
    strip affix value = maybe (maybe value id (T.stripSuffix affix value)) id (T.stripPrefix affix value)
