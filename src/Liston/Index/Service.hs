-- | Keeps the graph of a project current and hands out snapshots of it.
module Liston.Index.Service
  ( Indexer
  , newIndexer
  , Snapshot(..)
  , IndexStats(..)
  , refresh
  , resolveRoot
  ) where

import Control.Concurrent (getNumCapabilities)
import Control.Concurrent.MVar
import Control.Exception (SomeException, evaluate, throwIO, try)
import Control.Monad (forM, forM_, unless, when)
import qualified Crypto.Hash.SHA1 as SHA1
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.List (mapAccumL, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, isJust)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Set as Set
import Data.Time.Clock.POSIX (getPOSIXTime)
import Database.SQLite.Simple (Connection, withImmediateTransaction)
import Liston.Core.Parallel (parallelMap)
import Liston.Core.Text
import Liston.Core.Types
import Liston.Data.LocaleAudit
import Liston.Data.PO (auditPOPluralForms)
import Liston.Extract
import Liston.Extract.Data (localeForPath)
import Liston.Index.ProjectConfig
import Liston.Index.Resolver
import Liston.Index.Scanner
import Liston.Query.Graph
import Liston.Storage.SQLite
import System.Directory (canonicalizePath, doesDirectoryExist, getHomeDirectory)
import System.FilePath (takeBaseName, takeDirectory, (</>))

data IndexStats = IndexStats
  { statFiles :: Int
  , statUpdated :: Int
  , statRemoved :: Int
  , statSymbols :: Int
  , statEdges :: Int
  , statResolved :: Int
  , statErrors :: [(FilePath, Text)]
  } deriving (Eq, Show)

data Snapshot = Snapshot
  { snapRoot :: FilePath
  , snapGraph :: Graph
  , snapIssues :: [LocaleIssue]
  , snapStats :: IndexStats
  , snapFiles :: Map.Map FilePath FileRecord
  , snapNodes :: [GraphNode]           -- ^ ordered by file and line
  , snapRows :: [(Int, GraphEdge)]     -- ^ edges with their database rows, in the same order
  , snapMessages :: [LocaleMessage]
  , snapGeneration :: Maybe Text       -- ^ identifies the database contents this was read from
  }

-- | One lock and one cached graph per project root.
newtype Indexer = Indexer (MVar (Map.Map FilePath (MVar (Maybe Snapshot))))

newIndexer :: IO Indexer
newIndexer = Indexer <$> newMVar Map.empty

-- | Validate a requested project directory. Indexing a home directory or the
-- file-system root is always a mistake.
resolveRoot :: FilePath -> IO FilePath
resolveRoot requested = do
  exists <- doesDirectoryExist requested
  unless exists $ throwIO (userError ("Project directory does not exist: " ++ requested))
  root <- canonicalizePath requested
  home <- getHomeDirectory >>= canonicalizePath
  when (root == home || takeDirectory root == root) $
    throwIO (userError ("Refusing to index " ++ root ++ ". Pass the project directory as project_path."))
  pure root

-- | Bring the index up to date and return the current graph. When nothing
-- changed this only compares sizes and modification times.
refresh :: Indexer -> Bool -> FilePath -> IO Snapshot
refresh (Indexer projects) force requested = do
  root <- resolveRoot requested
  slot <- modifyMVar projects $ \known -> case Map.lookup root known of
    Just slot -> pure (known, slot)
    Nothing -> do
      slot <- newMVar Nothing
      pure (Map.insert root slot known, slot)
  modifyMVar slot $ \cached -> do
    snapshot <- withProjectDatabase root (updateIndex root force cached)
    pure (Just snapshot, snapshot)

updateIndex :: FilePath -> Bool -> Maybe Snapshot -> Connection -> IO Snapshot
updateIndex root force cached connection = do
  stored <- getMetadata connection "extractor_version"
  generation <- getMetadata connection "generation"
  let rebuild = force || stored /= Just extractorVersion
      -- Another process may have written the database since.
      valid = case cached of
        Just snapshot | not rebuild, generation /= Nothing, snapGeneration snapshot == generation -> Just snapshot
        _ -> Nothing
  previous <- case valid of
    Just snapshot -> pure (snapFiles snapshot)
    Nothing | rebuild -> pure Map.empty
            | otherwise -> Map.fromList . map (\r -> (fileRecordPath r, r)) <$> loadFiles connection
  scan <- scanProject previous root
  configs <- fmap catMaybes . forM (scanConfigs scan) $ \path -> fmap ((,) path) <$> readTextFile (root </> path)
  oldFingerprint <- getMetadata connection "config_fingerprint"
  let current = Map.fromList [(fileRecordPath r, r) | r <- scanRecords scan]
      changed = [r | r <- Map.elems current, fmap fileRecordHash (Map.lookup (fileRecordPath r) previous) /= Just (fileRecordHash r)]
      touched = [r | r <- Map.elems current, Just old <- [Map.lookup (fileRecordPath r) previous], old /= r, fileRecordHash old == fileRecordHash r]
      removed = Map.keys (previous `Map.difference` current)
      fingerprint = T.pack (concatMap show (BS.unpack (SHA1.hash (BC.unlines [TE.encodeUtf8 (T.pack p <> c) | (p, c) <- configs]))))
      stale = rebuild || not (null changed) || not (null removed) || oldFingerprint /= Just fingerprint
      config = readProjectConfig configs
      stats nodes edges errors = IndexStats
        { statFiles = Map.size current
        , statUpdated = length changed
        , statRemoved = length removed
        , statSymbols = length nodes
        , statEdges = length edges
        , statResolved = length (filter (isJust . edgeTargetId) edges)
        , statErrors = errors
        }
  case valid of
    Just snapshot | not stale, null touched ->
      pure snapshot { snapStats = (snapStats snapshot) { statUpdated = 0, statRemoved = 0 } }
    _ -> do
      capabilities <- getNumCapabilities
      extracted <- parallelMap capabilities (extractOne root) changed
      written <- withImmediateTransaction connection $ do
        now <- getMetadata connection "generation"
        if now /= generation then pure Nothing else Just <$> do
          (oldNodes, oldRows, oldMessages) <- case valid of
            Just snapshot -> pure (snapNodes snapshot, snapRows snapshot, snapMessages snapshot)
            Nothing | rebuild -> pure ([], [], [])
                    | otherwise -> (,,) <$> loadNodes connection <*> loadEdges connection <*> loadMessages connection
          let contents = [(record, either (const (Extracted [] [] [])) id result) | (record, result) <- extracted]
              replaced = Set.fromList (removed ++ map fileRecordPath changed)
              keep path = filter ((`Set.notMember` replaced) . path)
              rowBase = maximum (0 : map fst oldRows)
              newEdges = concatMap (sortOn edgeLine . exEdges . snd) contents
              nodes = mergeOn nodeFilePath (keep nodeFilePath oldNodes) (concatMap (sortOn nodeStartLine . exNodes . snd) contents)
              rows = mergeOn (edgeFilePath . snd) (keep (edgeFilePath . snd) oldRows) (zip [rowBase + 1 ..] newEdges)
              messages = mergeOn localeMessageFile (keep localeMessageFile oldMessages) (concatMap (exMessages . snd) contents)
          edges <- if stale then resolveEdges capabilities config nodes (map snd rows) else pure (map snd rows)
          let resolved = zip (map fst rows) edges
              -- New rows are written once, already resolved.
              fresh = filter ((> rowBase) . fst) resolved
              perFile = snd (mapAccumL (\rest (_, e) -> let (own, others) = splitAt (length (exEdges e)) rest in (others, own)) fresh contents)
              store = forM_ (zip contents perFile) $ \((record, e), own) -> insertFile connection record (exNodes e) own (exMessages e)
          if rebuild then rebuildIndex connection store else do
            forM_ (Set.toList replaced) (deleteFile connection)
            store
            forM_ touched (touchFile connection)
            updateResolution connection [(row, new) | ((row, old), new) <- zip rows edges, row <= rowBase, old /= new]
          when stale $ do
            issues <- auditProject root (Map.elems current) edges
            replaceLocaleIssues connection issues
            setMetadata connection "extractor_version" extractorVersion
            setMetadata connection "config_fingerprint" fingerprint
          next <- T.pack . show <$> getPOSIXTime
          setMetadata connection "generation" next
          issues <- loadLocaleIssues connection
          graph <- evaluate (buildGraph nodes edges messages)
          pure Snapshot
            { snapRoot = root, snapGraph = graph, snapIssues = issues
            , snapStats = stats nodes edges [(fileRecordPath r, e) | (r, Left e) <- extracted]
            , snapFiles = current, snapNodes = nodes, snapRows = resolved, snapMessages = messages, snapGeneration = Just next }
      -- Another process updated the index in the meantime: start from its result.
      maybe (updateIndex root force Nothing connection) pure written

-- | Merge two lists that are already ordered by the key.
mergeOn :: Ord k => (a -> k) -> [a] -> [a] -> [a]
mergeOn key = go
  where
    go [] right = right
    go left [] = left
    go (x : left) (y : right)
      | key x <= key y = x : go left (y : right)
      | otherwise = y : go (x : left) right

extractOne :: FilePath -> FileRecord -> IO (FileRecord, Either Text Extracted)
extractOne root record = do
  result <- try $ do
    bytes <- BS.readFile (root </> fileRecordPath record)
    outcome <- extractFile (fileRecordPath record) (fileRecordKind record) bytes
    -- Force the work here, on the worker thread; the records are strict.
    case outcome of
      Right e -> evaluate (sum (map (`seq` 1) (exNodes e)) + sum (map (`seq` 1) (exEdges e)) + sum (map (`seq` (1 :: Int)) (exMessages e))) >> pure outcome
      Left _ -> pure outcome
  pure (record, either (\e -> Left (tshow (e :: SomeException))) id result)

-- | The audit reads catalogues again because duplicate entries and plural
-- headers have no place in the message table.
auditProject :: FilePath -> [FileRecord] -> [GraphEdge] -> IO [LocaleIssue]
auditProject root records edges = do
  catalogues <- forM [r | r <- records, isCatalogue r] $ \record -> do
    let path = fileRecordPath record
    bytes <- either (\e -> const BS.empty (e :: SomeException)) id <$> try (BS.readFile (root </> path))
    result <- extractFile path (fileRecordKind record) bytes
    let locale = maybe (T.pack (takeBaseName path)) id (localeForPath path)
        plural = if fileRecordKind record == GettextPoFile then auditPOPluralForms path locale (TE.decodeUtf8Lenient bytes) else []
    pure (either (const []) exMessages result, plural)
  let usages = [LocaleUsage (edgeTargetName e) (edgeFilePath e) (edgeLine e) | e <- edges, edgeKind e == ReferencesLocaleKey]
  pure (auditLocale usages (concatMap fst catalogues) ++ concatMap snd catalogues)
  where
    isCatalogue r = fileRecordKind r == GettextPoFile || (fileRecordKind r == JsonDataFile && isJust (localeForPath (fileRecordPath r)))
