-- | Is it safe to rename or delete a symbol?
module Liston.Query.Rename (checkRename) where

import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Liston.Core.Text
import Liston.Core.Types
import Liston.Query.Graph
import Liston.Query.Source

checkRename :: Graph -> FilePath -> [FilePath] -> GraphNode -> IO Text
checkRename graph root files target = do
  sources <- newSources root
  let ident = nodeId target
      name = nodeName target
      members = if isContainer target then membersOf graph target else []
      direct = [e | e <- incoming graph ident, edgeKind e /= Contains]
      overriding = [ e | e <- direct ++ outgoing graph ident, edgeReceiver e == Just "via override" ]
      uses = [e | e <- direct, edgeReceiver e /= Just "via override"]
      (sure, probable) = (filter trusted uses, filter (not . trusted) uses)
      unresolved = [ e | e <- Map.findWithDefault [] name (gUnresolved graph), edgeKind e /= Imports, edgeSourceId e /= ident, edgeReceiver e /= Just "export:default"
                       , maybe False ((== family (nodeLanguage target)) . family . nodeLanguage) (sourceNode graph e) ]
      memberUses = sum [length [() | e <- incoming graph (nodeId m), edgeKind e /= Contains, not (inside e)] | m <- members]
      inside e = maybe False (\n -> nodeFilePath n == nodeFilePath target && nodeStartLine n >= nodeStartLine target && nodeEndLine n <= nodeEndLine target) (sourceNode graph e)
      accounted = Set.fromList ([(edgeFilePath e, edgeLine e) | e <- uses ++ unresolved] ++ [(nodeFilePath n, row) | n <- Map.findWithDefault [] name (gByName graph), row <- [nodeStartLine n .. min (nodeEndLine n) (nodeStartLine n + 3)]])
  textual <- if T.length name < 3 then pure [] else concat <$> mapM (occurrences sources name accounted) files
  let (code, prose) = (filter (not . thd) textual, filter thd textual)
      stringy = [hit | hit@(_, _, text, _) <- code, inString name text]
      other = [hit | hit@(_, _, text, _) <- code, not (inString name text)]
      external = not (null (nodeDecorators target))
      verdict
        | not (null sure) || memberUses > 0 = "**In use.** Update every confirmed reference together with the declaration."
        | not (null probable) || not (null unresolved) = "**Probably in use.** Check the unproven references below first."
        | external = "**Registered through a decorator or annotation.** A framework may call it even though no code does."
        | not (null code) = "**No resolved references**, but the name appears elsewhere. Check those lines first."
        | otherwise = "**No references found.** Static analysis cannot see reflection, frameworks or other repositories."
  pure $ T.unlines $
    [ "## Rename or delete `" <> nodeQualifiedName target <> "`", kindLabel target <> " · " <> location target, "", verdict, "" ]
    ++ part "Confirmed references" (map edgeLine' (sortOn position sure))
    ++ part "Probable references (matched by name)" (map edgeLine' (sortOn position probable))
    ++ part "Unresolved uses of the same name" (map edgeLine' (sortOn position unresolved))
    ++ ["Its members are used " <> tshow memberUses <> " times from outside.\n" | memberUses > 0]
    ++ part "Overrides and implementations that must change too" [ "- `" <> nodeQualifiedName n <> "` (" <> location n <> ")" | e <- overriding, other' <- [edgeSourceId e, maybe "" id (edgeTargetId e)], other' /= ident, Just n <- [node graph other'] ]
    ++ part "Inside string literals (reflection, routing, configuration)" (map hitLine stringy)
    ++ part "Other occurrences in code and data" (map hitLine other)
    ++ part "Comments and documentation" (map hitLine prose)
  where
    thd (_, _, _, flag) = flag
    position e = (edgeFilePath e, edgeLine e)
    family l = if l == "typescript" then "javascript" else l
    edgeLine' e = "- " <> T.pack (edgeFilePath e) <> ":" <> tshow (edgeLine e) <> " — `" <> maybe "?" nodeQualifiedName (sourceNode graph e) <> "` " <> describeEdge e { edgeConfidence = Exact } <> " it"
    hitLine (path, row, text, _) = "- " <> T.pack path <> ":" <> tshow row <> ": `" <> clip 120 (T.replace "`" "'" text) <> "`"
    part _ [] = []
    part title rows = ["### " <> title <> " (" <> tshow (length rows) <> ")"] ++ take 40 rows ++ ["- … " <> tshow (length rows - 40) <> " more" | length rows > 40] ++ [""]
    nodeDecorators n = [c | c <- take 1 (T.unpack (nodeSignature n)), c `elem` ("@[#" :: String)]

occurrences :: Sources -> Text -> Set.Set (FilePath, Int) -> FilePath -> IO [(FilePath, Int, Text, Bool)]
occurrences sources name accounted path = do
  rows <- linesOf sources path
  pure [ (path, row, T.strip line, commented name line) | (row, line) <- zip [1 ..] rows, hasWord name line, Set.notMember (path, row) accounted ]

-- | The name only follows a comment marker on this line.
commented :: Text -> Text -> Bool
commented name line = any (`T.isPrefixOf` stripped) ["//", "#", "--", "*", "/*", "<!--", "\"\"\""] || any follows [" // ", " # ", " -- "]
  where
    stripped = T.stripStart line
    follows marker = let (before, after) = T.breakOn marker line in not (T.null after) && not (hasWord name before)

-- | Whether the first whole-word occurrence sits between quotes.
inString :: Text -> Text -> Bool
inString name = go Nothing Nothing
  where
    go :: Maybe Char -> Maybe Char -> Text -> Bool
    go quote previous rest = case T.uncons rest of
      Nothing -> False
      Just (c, more)
        | T.isPrefixOf name rest, maybe True (not . isIdentChar) previous, maybe True (not . isIdentChar . fst) (T.uncons (T.drop (T.length name) rest)) -> quote /= Nothing
        | c == '\\', Just _ <- quote -> go quote (Just c) (T.drop 1 more)
        | Just c == quote -> go Nothing (Just c) more
        -- An apostrophe after a letter is a prime or a contraction.
        | quote == Nothing, c `elem` ("\"'`" :: String), not (c == '\'' && maybe False isIdentChar previous) -> go (Just c) (Just c) more
        | otherwise -> go quote (Just c) more
