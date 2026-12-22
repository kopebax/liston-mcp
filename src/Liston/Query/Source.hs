-- | Source excerpts for answers.
module Liston.Query.Source (Sources, newSources, linesOf, excerpt, lineAt) where

import Data.IORef
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Liston.Core.Text
import Liston.Core.Types
import System.FilePath ((</>))

-- | Reads each file at most once per answer.
data Sources = Sources FilePath (IORef (Map.Map FilePath [Text]))

newSources :: FilePath -> IO Sources
newSources root = Sources root <$> newIORef Map.empty

linesOf :: Sources -> FilePath -> IO [Text]
linesOf (Sources root cache) path = do
  known <- Map.lookup path <$> readIORef cache
  case known of
    Just found -> pure found
    Nothing -> do
      found <- maybe [] (map (T.dropWhileEnd (== '\r')) . T.lines) <$> readTextFile (root </> path)
      modifyIORef' cache (Map.insert path found)
      pure found

lineAt :: Sources -> FilePath -> Int -> IO Text
lineAt sources path row = do
  rows <- linesOf sources path
  pure (case drop (row - 1) rows of { found : _ | row > 0 -> T.strip found; _ -> "" })

-- | Numbered source of a declaration, cut to a token budget.
excerpt :: Sources -> GraphNode -> Int -> IO (Text, Bool)
excerpt sources n budget = do
  rows <- linesOf sources (nodeFilePath n)
  let selected = zip [nodeStartLine n ..] (take (nodeEndLine n - nodeStartLine n + 1) (drop (nodeStartLine n - 1) rows))
      go _ [] = ([], False)
      go left ((row, line) : rest)
        | cost > left = ([], True)
        | otherwise = let (more, cut) = go (left - cost) rest in (numbered : more, cut)
        where numbered = tshow row <> "  " <> line
              cost = estimateTokens numbered + 1
      (kept, truncated) = go budget selected
  pure (T.unlines kept, truncated)
