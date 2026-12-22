-- | Everything needed to change one symbol, within a token budget.
module Liston.Query.EditContext (editContext) where

import Data.List (sortOn)
import Data.Maybe (mapMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Liston.Core.Text
import Liston.Core.Types
import Liston.Query.Graph
import Liston.Query.Source
import Liston.Query.Tests (testsReaching)

editContext :: Graph -> FilePath -> GraphNode -> Int -> IO Text
editContext graph root target budget = do
  sources <- newSources root
  -- The declaration itself comes first, but callers must still fit.
  (body, truncated) <- excerpt sources target (budget * 6 `div` 10)
  let ident = nodeId target
      heading = "## " <> nodeQualifiedName target <> "\n" <> kindLabel target <> " · " <> nodeLanguage target <> " · " <> location target
      code = "```" <> nodeLanguage target <> "\n" <> body <> "```"
        <> (if truncated then "\nTruncated. Read the rest from " <> T.pack (nodeFilePath target) <> "." else "")
      related = [e | e <- incoming graph ident, edgeKind e /= Contains]
      calls = [e | e <- outgoing graph ident, edgeKind e /= Contains, edgeKind e /= Imports, edgeTargetId e /= Just ident]
      members = membersOf graph target
      tests = testsReaching graph target
      memberUse = [ (m, length [() | e <- incoming graph (nodeId m), edgeKind e /= Contains]) | m <- members ]
  callers <- mapM (callerLine sources) (firstPerSource (sortOn (\e -> (edgeConfidence e, maybe True (isTestPath . nodeFilePath) (sourceNode graph e))) (filter (not . fromTest) related)))
  let calleeLines =
        [ "- " <> describeEdge e <> " `" <> clip 160 (label t) <> "` (" <> location t <> ")" <> (if T.null (nodeDocComment t) then "" else " — " <> clip 80 (nodeDocComment t))
        | e <- firstPerTarget (sortOn edgeConfidence calls), Just t <- [edgeTargetId e >>= node graph] ]
      externals = Set.toList (Set.fromList [edgeTargetName e | e <- calls, edgeKind e == Calls, edgeTargetId e == Nothing, edgeReceiver e /= Just "?"])
      literals = Set.toList (Set.fromList
        [ literal | e <- calls, Just literal <- [case (edgeKind e, edgeReceiver e) of
            (ReferencesObject, Just r) | T.isPrefixOf "event:" r || T.isPrefixOf "api:" r -> Just (r <> " `" <> edgeTargetName e <> "`")
            (ReferencesDataKey, Just "environment") -> Just ("environment `" <> edgeTargetName e <> "`")
            (ReferencesDataKey, _) -> Just ("key `" <> edgeTargetName e <> "`")
            (DefinesDataKey, _) -> Just ("serialized as `" <> edgeTargetName e <> "`")
            (ReferencesLocaleKey, _) -> Just ("translation `" <> edgeTargetName e <> "`")
            _ -> Nothing] ])
      siblings = [n | n <- neighbours, nodeId n /= ident]
      neighbours = case [owner | e <- incoming graph ident, edgeKind e == Contains, Just owner <- [sourceNode graph e]] of
        owner : _ -> owner : membersOf graph owner
        [] -> []
  pure (fit budget
    [ section "" [heading]
    , section "" [code]
    , section ("Used by (" <> tshow (length callers) <> ")") callers
    , section "Members" ["- `" <> clip 120 (label m) <> "` L" <> tshow (nodeStartLine m) <> (if uses > 0 then " · used " <> tshow uses <> "×" else "") | (m, uses) <- memberUse, nodeKind target /= TableSymbol]
    , section "Depends on" calleeLines
    , section "Tests" ["- `" <> nodeQualifiedName t <> "` (" <> location t <> ")" <> why | (t, why) <- take 12 tests]
    , section "Literals shared with other files" (map ("- " <>) literals)
    , section "Same scope" ["- `" <> clip 100 (label n) <> "` L" <> tshow (nodeStartLine n) | n <- siblings]
    , section "Outside the project or unresolved" [T.intercalate ", " (map (\x -> "`" <> x <> "`") (take 40 externals)) | not (null externals)]
    , if null callers && null tests then "No static uses were found. Reflection, frameworks and other repositories are not visible here.\n" else ""
    ])
  where
    fromTest e = maybe False (isTestPath . nodeFilePath) (sourceNode graph e) && not (isTestPath (nodeFilePath target))
    label n = if T.null (nodeSignature n) then nodeQualifiedName n else T.replace "`" "'" (nodeSignature n)
    callerLine sources e = do
      text <- lineAt sources (edgeFilePath e) (edgeLine e)
      let from = maybe (T.pack (edgeFilePath e)) nodeQualifiedName (sourceNode graph e)
      pure ("- `" <> from <> "` " <> describeEdge e <> " it at " <> T.pack (edgeFilePath e) <> ":" <> tshow (edgeLine e)
        <> (if edgeKind e == Imports || T.null text then "" else ": `" <> clip 140 (T.replace "`" "'" text) <> "`"))
    firstPerSource = firstBy (\e -> (edgeSourceId e, edgeKind e))
    firstPerTarget = firstBy edgeTargetId

firstBy :: Ord k => (a -> k) -> [a] -> [a]
firstBy key = go Set.empty
  where
    go _ [] = []
    go seen (x : xs) | Set.member (key x) seen = go seen xs
                     | otherwise = x : go (Set.insert (key x) seen) xs

section :: Text -> [Text] -> Text
section _ [] = ""
section "" rows = T.unlines rows
section title rows = T.unlines (("### " <> title) : rows)

-- | Keep whole lines, in order of importance, until the budget is used up.
fit :: Int -> [Text] -> Text
fit budget sections = T.intercalate "\n" (go budget (filter (not . T.null) sections))
  where
    go _ [] = []
    go left (s : rest)
      | estimateTokens s <= left = s : go (left - estimateTokens s) rest
      | otherwise =
          let rows = T.lines s
              kept = takeWhileSum left rows
          in [T.unlines (kept ++ ["- … " <> tshow (length rows - length kept) <> " more lines omitted to stay within " <> tshow budget <> " tokens"]) | length kept > 1]
             ++ (if length kept > 1 then [] else go left (mapMaybe Just rest))
    takeWhileSum _ [] = []
    takeWhileSum left (r : rs) | cost + 20 > left = []
                               | otherwise = r : takeWhileSum (left - cost) rs
      where cost = estimateTokens r + 1
