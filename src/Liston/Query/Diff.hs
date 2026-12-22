-- | What a git diff changes and what depends on it.
module Liston.Query.Diff (diffImpact, parseHunks, Hunk(..)) where

import qualified Data.ByteString as BS
import Data.Char (isDigit)
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, mapMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Liston.Core.Text
import Liston.Core.Types
import Liston.Extract
import Liston.Parser.TreeSitter (langForPath)
import Liston.Query.Graph
import Liston.Query.Impact (dependents)
import Liston.Query.Tests (testsReaching)
import System.Exit (ExitCode(..))
import System.IO (hClose)
import System.Process
import System.Timeout (timeout)
import Control.Concurrent (forkIO)
import Control.Concurrent.MVar

data Hunk = Hunk { hunkOld :: (Int, Int), hunkNew :: (Int, Int) } deriving (Eq, Show)

-- | File → hunks from @git diff --unified=0@. Deleted files map to the old path.
parseHunks :: Text -> Map.Map FilePath [Hunk]
parseHunks = go Nothing Nothing . T.lines
  where
    go _ _ [] = Map.empty
    go old new (line : rest)
      | T.isPrefixOf "diff --git " line = go Nothing Nothing rest
      | Just path <- T.stripPrefix "--- " line = go (name path) new rest
      | Just path <- T.stripPrefix "+++ " line = go old (name path) rest
      | T.isPrefixOf "@@ " line, Just path <- maybe old Just new, Just hunk <- parseHunk line =
          -- Skip the hunk body so that content is never read as a header.
          let body = snd (hunkOld hunk) + snd (hunkNew hunk)
          in Map.insertWith (++) path [hunk] (go old new (dropBody body rest))
      | otherwise = go old new rest
    dropBody 0 rows = rows
    dropBody n (row : rows) | T.isPrefixOf "\\" row = dropBody n rows
                            | otherwise = dropBody (n - 1 :: Int) rows
    dropBody _ [] = []
    name path = case unquote (T.dropWhileEnd (== '\t') path) of
      "/dev/null" -> Nothing
      p -> Just (T.unpack (T.drop 2 p))
    unquote p = if T.isPrefixOf "\"" p then T.replace "\\\"" "\"" (T.dropAround (== '"') p) else p
    parseHunk line = case T.words line of
      _ : old : new : _ -> Hunk <$> range (T.drop 1 old) <*> range (T.drop 1 new)
      _ -> Nothing
    range value = case T.splitOn "," value of
      [start] | digits start -> Just (int start, 1)
      [start, count] | digits start, digits count -> Just (int start, int count)
      _ -> Nothing
    digits t = not (T.null t) && T.all isDigit t
    int = read . T.unpack

git :: FilePath -> [String] -> IO (Either Text BS.ByteString)
git root arguments = do
  let command = (proc "git" (["-C", root, "-c", "core.quotepath=off", "-c", "core.fsmonitor=false", "--no-optional-locks"] ++ arguments)) { std_in = NoStream, std_out = CreatePipe, std_err = CreatePipe }
  result <- timeout 30000000 $ withCreateProcess command $ \_ out err handle -> case (out, err) of
    (Just o, Just e) -> do
      errors <- newEmptyMVar
      _ <- forkIO (BS.hGetContents e >>= putMVar errors)
      output <- BS.hGetContents o
      problem <- takeMVar errors
      hClose o
      code <- waitForProcess handle
      pure (if code == ExitSuccess then Right output else Left (T.strip (TE.decodeUtf8Lenient problem)))
    _ -> pure (Left "could not start git")
  pure (fromMaybe (Left "git took longer than 30 seconds") result)

diffImpact :: Graph -> FilePath -> Text -> IO (Text, [GraphNode])
diffImpact graph root base
  | T.isPrefixOf "-" base || T.any (`elem` ("\n\0" :: String)) base = pure ("Invalid base_ref.\n", [])
  | otherwise = do
      let worktree = T.toLower base `elem` ["working", "unstaged"]
          revision = [T.unpack base | not worktree]
      diff <- git root (["diff", "--no-ext-diff", "--no-textconv", "--no-color", "--no-renames", "--relative", "--unified=0"] ++ revision ++ ["--"])
      untracked <- git root ["ls-files", "--others", "--exclude-standard"]
      case diff of
        Left problem -> pure ("`git diff` failed: " <> clip 300 problem <> "\n", [])
        Right output -> report (parseHunks (TE.decodeUtf8Lenient output)) (either (const []) (map T.unpack . T.lines . TE.decodeUtf8Lenient) untracked) (if worktree then ":" else T.unpack base <> ":")
  where
    report hunks untracked prefix = do
      let added = [p | p <- untracked, Map.member p (gByFile graph)]
          touched = nubOrd (concat [touchedBy path h | (path, hs) <- Map.toList hunks, h <- hs] ++ concat [filter (not . isModule) (Map.findWithDefault [] p (gByFile graph)) | p <- added])
      before <- fmap concat $ mapM (previousNodes prefix) [p | p <- Map.keys hunks, Just _ <- [langForPath p]]
      let old = Map.fromList [(nodeId n, n) | n <- before]
          removed = [n | n <- before, not (isModule n), nodeKind n /= FieldSymbol, Map.notMember (nodeId n) (gNodes graph)]
          moved n = [m | m <- Map.findWithDefault [] (nodeName n) (gByName graph), nodeKind m == nodeKind n, Map.notMember (nodeId m) old]
          resigned = [n | n <- touched, Just o <- [Map.lookup (nodeId n) old], nodeSignature o /= nodeSignature n, nodeKind n /= ConstantSymbol]
          impact = [x | x@(_, n, _, _) <- dependents graph 2 touched, nodeId n `notElem` map nodeId touched]
          tests = nubOrd [t | n <- touched, (t, _) <- testsReaching graph n]
          leftovers n = [e | e <- Map.findWithDefault [] (nodeName n) (gUnresolved graph), edgeReceiver e /= Just "?"]
          changedFiles = Map.keys hunks ++ added
      if null changedFiles then pure ("No changes against `" <> base <> "`.\n", []) else pure
        ( T.unlines $
            [ "## Diff impact against `" <> base <> "`", ""
            , tshow (length changedFiles) <> " files changed, " <> tshow (length touched) <> " symbols touched, " <> tshow (length impact) <> " dependents within two steps.", "" ]
            ++ part "Changed signatures" [ "- `" <> clip 160 (nodeSignature n) <> "` (" <> location n <> ") was `" <> maybe "" (clip 160 . nodeSignature) (Map.lookup (nodeId n) old) <> "`" | n <- resigned ]
            ++ part "Removed symbols" [ "- `" <> nodeQualifiedName n <> "` from " <> T.pack (nodeFilePath n)
                   <> (case moved n of { m : _ -> ", now " <> location m; [] -> case leftovers n of { [] -> ", no remaining uses found"; es -> ", still used at " <> T.intercalate ", " [T.pack (edgeFilePath e) <> ":" <> tshow (edgeLine e) | e <- take 5 es] } })
                 | n <- removed ]
            ++ part "Touched symbols" [ "- `" <> nodeQualifiedName n <> "` — " <> kindLabel n <> ", " <> location n | n <- touched ]
            ++ part "Dependents" [ "- `" <> nodeQualifiedName n <> "` " <> describeEdge e <> " `" <> edgeTargetName e <> "` at " <> T.pack (edgeFilePath e) <> ":" <> tshow (edgeLine e) | (_, n, e, _) <- impact ]
            ++ part "Tests to run" [ "- `" <> nodeQualifiedName t <> "` (" <> location t <> ")" | t <- tests ]
            ++ part "Changed files without indexed symbols" [ "- " <> T.pack p | p <- changedFiles, Map.notMember p (gByFile graph), p `notElem` map nodeFilePath before ]
        , touched ++ [n | (_, n, _, _) <- impact] )
    isModule n = nodeKind n `elem` [ModuleSymbol, FileSymbol]
    part _ [] = []
    part title rows = ["### " <> title] ++ take 40 rows ++ ["- … " <> tshow (length rows - 40) <> " more" | length rows > 40] ++ [""]
    previousNodes prefix path = do
      content <- git root ["show", prefix ++ "./" ++ path]
      case content of
        Left _ -> pure []
        Right bytes -> either (const []) exNodes <$> extractFile path SourceFile bytes
    -- The innermost declarations that overlap a hunk.
    touchedBy path (Hunk _ (start, count)) =
      let (from, to) = if count == 0 then (start, start + 1) else (start, start + count - 1)
          inside = [n | n <- Map.findWithDefault [] path (gByFile graph), nodeStartLine n <= to, nodeEndLine n >= from, not (isModule n)
                      , count /= 0 || (nodeStartLine n <= start && nodeEndLine n > start)]
          encloses a b = nodeId a /= nodeId b && nodeStartLine a <= nodeStartLine b && nodeEndLine a >= nodeEndLine b && (nodeStartLine a, nodeEndLine a) /= (nodeStartLine b, nodeEndLine b)
          coveredByInner a = any (\b -> encloses a b && nodeStartLine b <= from && nodeEndLine b >= to) inside
          headerOnly a = nodeStartLine a >= from || not (any (encloses a) inside)
      in [a | a <- inside, not (coveredByInner a), headerOnly a || not (isContainer a)]

nubOrd :: [GraphNode] -> [GraphNode]
nubOrd found = sortOn (\n -> (nodeFilePath n, nodeStartLine n)) (mapMaybe id (go Set.empty found))
  where
    go _ [] = []
    go seen (n : ns) | Set.member (nodeId n) seen = go seen ns
                     | otherwise = Just n : go (Set.insert (nodeId n) seen) ns
