-- | Incremental indexing, scanning and storage.
module IndexSpec (indexTests) where

import Control.Exception (SomeException, try)
import Data.List (sort)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Fixtures
import Harness
import Liston.Core.Types
import Liston.Index.Service
import Liston.Query.Graph
import System.Directory
import System.FilePath ((</>))

edgesOf :: Snapshot -> [String]
edgesOf = sort . map show . gEdges . snapGraph

indexTests :: [Test]
indexTests = group "index"
  [ test "incremental updates equal a full rebuild" $ \r -> withProject
      [ ("a.py", "from b import go\n\ndef run():\n    go()\n"), ("b.py", "def go(): pass\n"), ("locales/en.json", "{\"k\": \"v\"}"), ("ui.js", "t('k'); t('later');\n") ] $ \root -> do
      indexer <- newIndexer
      first <- refresh indexer False root
      equal r "first run" (4, 0) (statUpdated (snapStats first), statRemoved (snapStats first))
      unchanged <- refresh indexer False root
      equal r "nothing to do" 0 (statUpdated (snapStats unchanged))
      -- The target moves to another module; only the import line follows.
      write root "c.py" "def go(): pass\n"
      write root "a.py" "from c import go\n\n\ndef run():\n    go()\n"
      removeFile (root </> "b.py")
      write root "locales/en.json" "{\"k\": \"v\", \"later\": \"w\"}"
      second <- refresh indexer False root
      equal r "changed files" (3, 1) (statUpdated (snapStats second), statRemoved (snapStats second))
      check r "relinked" (any (\e -> edgeTargetId e == Just "c.py::go" && edgeKind e == Calls) (gEdges (snapGraph second)))
      equal r "audit follows" [] (snapIssues second)
      fresh <- newIndexer >>= \other -> refresh other True root
      equal r "same edges" (edgesOf fresh) (edgesOf second)
      equal r "same nodes" (gNodes (snapGraph fresh)) (gNodes (snapGraph second))
      stored <- newIndexer >>= \other -> refresh other False root
      equal r "same edges from disk" (gEdges (snapGraph second)) (gEdges (snapGraph stored))
  , test "two servers share one index" $ \r -> withProject [("a.py", "def one(): pass\n"), ("b.py", "from a import one\none()\n")] $ \root -> do
      left <- newIndexer
      right <- newIndexer
      _ <- refresh left False root
      _ <- refresh right False root
      write root "a.py" "def one(): pass\ndef two(): pass\n"
      _ <- refresh left False root
      write root "b.py" "from a import two\n\ntwo()\n"
      -- The right server has an outdated graph of a.py in memory.
      seen <- refresh right False root
      again <- refresh left False root
      check r "linked" (any ((== Just "a.py::two") . edgeTargetId) (gEdges (snapGraph seen)))
      equal r "both agree" (edgesOf seen) (edgesOf again)
      equal r "nothing left to read" 0 (statUpdated (snapStats again))
  , test "a new target relinks files that did not change" $ \r -> withProject [("a.py", "from b import go\ngo()\n"), ("b.py", "")] $ \root -> do
      indexer <- newIndexer
      _ <- refresh indexer False root
      write root "b.py" "def go(): pass\n"
      later <- refresh indexer False root
      check r "linked" (any ((== Just "b.py::go") . edgeTargetId) (filter ((== Calls) . edgeKind) (gEdges (snapGraph later))))
  , test "manifest changes relink" $ \r -> withProject [("a.ts", "import { x } from '~/x';\nx();\n"), ("lib/x.ts", "export function x() {}\n")] $ \root -> do
      indexer <- newIndexer
      before <- refresh indexer False root
      check r "unlinked at first" (all ((/= Just "lib/x.ts::x") . edgeTargetId) (gEdges (snapGraph before)))
      write root "tsconfig.json" "{\"compilerOptions\":{\"paths\":{\"~/*\":[\"lib/*\"]}}}"
      after <- refresh indexer False root
      check r "linked by the new alias" (any ((== Just "lib/x.ts::x") . edgeTargetId) (gEdges (snapGraph after)))
  , test "scan rules" $ \r -> withProject
      [ (".gitignore", "gen/\n*.tmp.py\n"), ("gen/a.py", "x = 1\n"), ("b.tmp.py", "x = 1\n"), ("node_modules/m/i.js", "f()\n"), ("keep.py", "x = 1\n"), ("sub/.git/HEAD", "ref\n"), ("sub/s.py", "x = 1\n")
      , ("big.min.js", T.replicate 30000 "a;"), ("package-lock.json", "{}"), ("bin.py", "a\0b") ] $ \root -> do
      createFileLink (root </> "keep.py") (root </> "link.py")
      snapshot <- snapshotOf root
      equal r "files" ["keep.py"] (Map.keys (snapFiles snapshot))
      ignore <- readFile (root </> ".liston/.gitignore")
      equal r "the index ignores itself" "*\n" ignore
  , test "unsafe roots are refused" $ \r -> do
      home <- getHomeDirectory
      indexer <- newIndexer
      let refused path = either (const True) (const False) <$> (try (refresh indexer False path) :: IO (Either SomeException Snapshot))
      refused home >>= check r "home"
      refused "/" >>= check r "file-system root"
      refused "/nonexistent/liston" >>= check r "missing directory"
      doesDirectoryExist "/nonexistent" >>= check r "nothing was created" . not
  , test "duplicate PO entries are reported, not fatal" $ \r -> withProject [("po/pl.po", "msgid \"a\"\nmsgstr \"b\"\n\nmsgid \"a\"\nmsgstr \"c\"\n"), ("x.py", "_('a')\n")] $ \root -> do
      snapshot <- snapshotOf root
      equal r "issues" [(DuplicateLocaleKey, Just 4)] [(localeIssueKind i, localeIssueLine i) | i <- snapIssues snapshot]
  ]
