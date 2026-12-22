-- | SQLite persistence for the local project graph. This module stores and
-- loads; all interpretation happens in memory.
module Liston.Storage.SQLite
  ( databasePath
  , withProjectDatabase
  , withReadOnlyDatabase
  , loadFiles
  , loadNodes
  , loadEdges
  , loadMessages
  , loadLocaleIssues
  , insertFile
  , deleteFile
  , touchFile
  , updateResolution
  , replaceLocaleIssues
  , getMetadata
  , setMetadata
  , rebuildIndex
  , nodesNamed
  , nodesInFile
  ) where

import Control.Exception (bracket, throwIO)
import Control.Monad (unless, when)
import qualified Data.Aeson as A
import qualified Data.ByteString.Lazy as BL
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Database.SQLite.Simple
import Liston.Core.Types
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath ((</>))

schemaVersion :: Int
schemaVersion = 1

databasePath :: FilePath -> FilePath
databasePath root = root </> ".liston" </> "graph.sqlite"

withProjectDatabase :: FilePath -> (Connection -> IO a) -> IO a
withProjectDatabase root action = do
  let directory = root </> ".liston"
      ignoreFile = directory </> ".gitignore"
  createDirectoryIfMissing True directory
  hasIgnore <- doesFileExist ignoreFile
  unless hasIgnore (writeFile ignoreFile "*\n")
  bracket (open (databasePath root)) close $ \connection -> do
    initialize connection
    action connection

-- | For the hook: never creates or migrates anything, and does not wait long.
withReadOnlyDatabase :: FilePath -> (Connection -> IO a) -> IO a
withReadOnlyDatabase root action = bracket (open (databasePath root)) close $ \connection -> do
  execute_ connection "PRAGMA query_only = ON"
  _ <- query_ connection "PRAGMA busy_timeout = 300" :: IO [Only Int]
  action connection

initialize :: Connection -> IO ()
initialize connection = do
  _ <- query_ connection "PRAGMA busy_timeout = 10000" :: IO [Only Int]
  execute_ connection "PRAGMA foreign_keys = ON"
  _ <- query_ connection "PRAGMA journal_mode = WAL" :: IO [Only Text]
  execute_ connection "PRAGMA synchronous = NORMAL"
  execute_ connection "CREATE TABLE IF NOT EXISTS schema_meta (version INTEGER NOT NULL)"
  versions <- query_ connection "SELECT version FROM schema_meta LIMIT 1"
  case versions of
    [] -> execute connection "INSERT INTO schema_meta (version) VALUES (?)" (Only schemaVersion)
    Only version : _ -> when (version > schemaVersion) $
      throwIO (userError "This index was written by a newer Liston. Update Liston or delete the .liston directory.")
  mapM_ (execute_ connection) (tables ++ indexes)

tables :: [Query]
tables =
    [ "CREATE TABLE IF NOT EXISTS files (path TEXT PRIMARY KEY, kind TEXT NOT NULL, content_hash TEXT NOT NULL, mtime INTEGER NOT NULL, size INTEGER NOT NULL)"
    , "CREATE TABLE IF NOT EXISTS nodes (id TEXT PRIMARY KEY, name TEXT NOT NULL, qualified_name TEXT NOT NULL, kind TEXT NOT NULL, file_path TEXT NOT NULL, start_line INTEGER NOT NULL, end_line INTEGER NOT NULL, signature TEXT NOT NULL, language TEXT NOT NULL, doc_comment TEXT NOT NULL, FOREIGN KEY (file_path) REFERENCES files(path) ON DELETE CASCADE)"
    , "CREATE TABLE IF NOT EXISTS edges (id INTEGER PRIMARY KEY AUTOINCREMENT, source_id TEXT NOT NULL, target_name TEXT NOT NULL, target_id TEXT, relation_kind TEXT NOT NULL, file_path TEXT NOT NULL, line INTEGER NOT NULL, receiver TEXT, confidence TEXT NOT NULL, FOREIGN KEY (file_path) REFERENCES files(path) ON DELETE CASCADE)"
    , "CREATE TABLE IF NOT EXISTS locale_messages (file_path TEXT NOT NULL, locale TEXT NOT NULL, msgid TEXT NOT NULL, msgctxt TEXT, msgid_plural TEXT, msgstr TEXT NOT NULL, plural_forms_json BLOB NOT NULL, placeholders_json BLOB NOT NULL, line INTEGER, PRIMARY KEY (file_path, locale, msgid, msgctxt), FOREIGN KEY (file_path) REFERENCES files(path) ON DELETE CASCADE)"
    , "CREATE TABLE IF NOT EXISTS locale_issues (id INTEGER PRIMARY KEY AUTOINCREMENT, issue_kind TEXT NOT NULL, msgid TEXT NOT NULL, locale TEXT, file_path TEXT, line INTEGER, details TEXT NOT NULL)"
    , "CREATE TABLE IF NOT EXISTS metadata (key TEXT PRIMARY KEY, value TEXT NOT NULL)"
    ]

indexes :: [Query]
indexes =
    [ "CREATE INDEX IF NOT EXISTS idx_nodes_name ON nodes(name)"
    , "CREATE INDEX IF NOT EXISTS idx_nodes_qualified_name ON nodes(qualified_name)"
    , "CREATE INDEX IF NOT EXISTS idx_nodes_file ON nodes(file_path)"
    , "CREATE INDEX IF NOT EXISTS idx_edges_source ON edges(source_id)"
    , "CREATE INDEX IF NOT EXISTS idx_edges_target ON edges(target_id, target_name)"
    , "CREATE INDEX IF NOT EXISTS idx_edges_file ON edges(file_path)"
    , "CREATE INDEX IF NOT EXISTS idx_locale_msgid ON locale_messages(msgid)"
    , "CREATE INDEX IF NOT EXISTS idx_locale_locale ON locale_messages(locale)"
    ]

-- | Decode a constructor name. The table is built once per type; a
-- derived Read instance would dominate the time to load a large graph.
readEnum :: (Show a, Enum a, Bounded a) => a -> Text -> a
readEnum fallback = \name -> Map.findWithDefault fallback name table
  where table = Map.fromList [(T.pack (show value), value) | value <- [minBound .. maxBound]]

fileKind :: Text -> FileKind
fileKind = readEnum SourceFile

symbolKind :: Text -> SymbolKind
symbolKind = readEnum FunctionSymbol

relationKind :: Text -> RelationKind
relationKind = readEnum ReferencesObject

confidenceOf :: Text -> Confidence
confidenceOf = readEnum Heuristic

issueKind :: Text -> LocaleIssueKind
issueKind = readEnum MissingLocaleKey

-- | Empty the index and fill it again. The indexes are created after the rows,
-- which is several times faster for a large project.
rebuildIndex :: Connection -> IO a -> IO a
rebuildIndex connection fill = do
  mapM_ (execute_ connection)
    [ "DROP INDEX IF EXISTS idx_nodes_name", "DROP INDEX IF EXISTS idx_nodes_qualified_name", "DROP INDEX IF EXISTS idx_nodes_file"
    , "DROP INDEX IF EXISTS idx_edges_source", "DROP INDEX IF EXISTS idx_edges_target", "DROP INDEX IF EXISTS idx_edges_file"
    , "DELETE FROM edges", "DELETE FROM nodes", "DELETE FROM locale_messages", "DELETE FROM locale_issues", "DELETE FROM files" ]
  result <- fill
  mapM_ (execute_ connection) indexes
  pure result

loadFiles :: Connection -> IO [FileRecord]
loadFiles connection = map toRecord <$> query_ connection "SELECT path, kind, content_hash, mtime, size FROM files ORDER BY path"
  where toRecord (path, kind, hash, mtime, size) = FileRecord path (fileKind kind) hash mtime size

nodeColumns :: Query
nodeColumns = "SELECT id, name, qualified_name, kind, file_path, start_line, end_line, signature, language, doc_comment FROM nodes "

toNode :: (Text, Text, Text, Text, FilePath, Int, Int, Text, Text, Text) -> GraphNode
toNode (ident, name, qualified, kind, path, start, end, signature, language, doc) =
  GraphNode ident name qualified (symbolKind kind) path start end signature language doc

loadNodes :: Connection -> IO [GraphNode]
loadNodes connection = map toNode <$> query_ connection (nodeColumns <> "ORDER BY file_path, start_line, id")

nodesNamed :: Connection -> Text -> IO [GraphNode]
nodesNamed connection name = map toNode <$> query connection (nodeColumns <> "WHERE name = ? OR qualified_name = ? ORDER BY file_path, start_line LIMIT 20") (name, name)

nodesInFile :: Connection -> FilePath -> IO [GraphNode]
nodesInFile connection path = map toNode <$> query connection (nodeColumns <> "WHERE file_path = ? ORDER BY start_line") (Only path)

-- | Edges with their row IDs, so that a new resolution can be written back.
loadEdges :: Connection -> IO [(Int, GraphEdge)]
loadEdges connection = share "" "" <$> query_ connection "SELECT id, source_id, target_name, target_id, relation_kind, file_path, line, receiver, confidence FROM edges ORDER BY file_path, line, id"
  where
    -- Consecutive rows come from the same file, so they share its path.
    share :: Text -> FilePath -> [(Int, Text, Text, Maybe Text, Text, Text, Int, Maybe Text, Text)] -> [(Int, GraphEdge)]
    share _ _ [] = []
    share previous path (row@(_, _, _, _, _, file, _, _, _) : rows)
      | file == previous = toEdge path row : share previous path rows
      | otherwise = let own = T.unpack file in toEdge own row : share file own rows
    toEdge path (row, source, name, target, kind, _, line, receiver, confidence) =
      (row, GraphEdge source name target (relationKind kind) path line receiver (confidenceOf confidence))

loadMessages :: Connection -> IO [LocaleMessage]
loadMessages connection = map toMessage <$> query_ connection
  "SELECT file_path, locale, msgid, msgctxt, msgid_plural, msgstr, plural_forms_json, placeholders_json, line FROM locale_messages ORDER BY file_path, line"
  where
    toMessage ((path, locale, key, context, plural) :. (body, forms, placeholders, line)) =
      LocaleMessage key (if context == Just "" then Nothing else context) plural locale body (list forms) (list placeholders) path line
    list = maybe [] id . A.decode . BL.fromStrict

loadLocaleIssues :: Connection -> IO [LocaleIssue]
loadLocaleIssues connection = map toIssue <$> query_ connection "SELECT issue_kind, msgid, locale, file_path, line, details FROM locale_issues ORDER BY id"
  where toIssue (kind, key, locale, path, line, details) = LocaleIssue (issueKind kind) key locale path line details

deleteFile :: Connection -> FilePath -> IO ()
deleteFile connection path = execute connection "DELETE FROM files WHERE path = ?" (Only path)

-- | Store a file that the index does not hold yet.
insertFile :: Connection -> FileRecord -> [GraphNode] -> [(Int, GraphEdge)] -> [LocaleMessage] -> IO ()
insertFile connection file nodes edges messages = do
  execute connection "INSERT INTO files (path, kind, content_hash, mtime, size) VALUES (?,?,?,?,?)"
    (fileRecordPath file, show (fileRecordKind file), fileRecordHash file, fileRecordMtime file, fileRecordSize file)
  executeMany connection
    "INSERT OR IGNORE INTO nodes (id,name,qualified_name,kind,file_path,start_line,end_line,signature,language,doc_comment) VALUES (?,?,?,?,?,?,?,?,?,?)"
    [ (nodeId n, nodeName n, nodeQualifiedName n, show (nodeKind n), nodeFilePath n, nodeStartLine n, nodeEndLine n, nodeSignature n, nodeLanguage n, nodeDocComment n) | n <- nodes ]
  executeMany connection
    "INSERT INTO edges (id,source_id,target_name,target_id,relation_kind,file_path,line,receiver,confidence) VALUES (?,?,?,?,?,?,?,?,?)"
    [ (row, edgeSourceId e, edgeTargetName e, edgeTargetId e, show (edgeKind e), edgeFilePath e, edgeLine e, edgeReceiver e, show (edgeConfidence e)) | (row, e) <- edges ]
  -- Duplicate keys are reported by the locale audit, which reads the files.
  executeMany connection
    "INSERT OR IGNORE INTO locale_messages (file_path,locale,msgid,msgctxt,msgid_plural,msgstr,plural_forms_json,placeholders_json,line) VALUES (?,?,?,?,?,?,?,?,?)"
    [ (localeMessageFile m, localeMessageLocale m, localeMessageKey m, maybe "" id (localeMessageContext m), localeMessagePluralKey m, localeMessageText m
      , A.encode (localeMessagePluralForms m), A.encode (localeMessagePlaceholders m), localeMessageLine m) | m <- messages ]

-- | The content is the same but the file was rewritten.
touchFile :: Connection -> FileRecord -> IO ()
touchFile connection file = execute connection "UPDATE files SET mtime = ?, size = ? WHERE path = ?" (fileRecordMtime file, fileRecordSize file, fileRecordPath file)

updateResolution :: Connection -> [(Int, GraphEdge)] -> IO ()
updateResolution connection changed = executeMany connection "UPDATE edges SET target_id = ?, confidence = ? WHERE id = ?"
  [(edgeTargetId e, show (edgeConfidence e), row) | (row, e) <- changed]

replaceLocaleIssues :: Connection -> [LocaleIssue] -> IO ()
replaceLocaleIssues connection issues = do
  execute_ connection "DELETE FROM locale_issues"
  executeMany connection "INSERT INTO locale_issues (issue_kind,msgid,locale,file_path,line,details) VALUES (?,?,?,?,?,?)"
    [ (show (localeIssueKind i), localeIssueKey i, localeIssueLocale i, localeIssueFile i, localeIssueLine i, localeIssueDetails i) | i <- issues ]

getMetadata :: Connection -> Text -> IO (Maybe Text)
getMetadata connection key = do
  rows <- query connection "SELECT value FROM metadata WHERE key = ?" (Only key)
  pure (case rows of { Only value : _ -> Just value; [] -> Nothing })

setMetadata :: Connection -> Text -> Text -> IO ()
setMetadata connection key value = execute connection "INSERT INTO metadata (key, value) VALUES (?, ?) ON CONFLICT(key) DO UPDATE SET value = excluded.value" (key, value)
