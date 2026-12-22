-- | A test runner that reports every failure instead of stopping at the first.
module Harness (Test, group, test, check, equal, contains, excludes, runTests, withProject, write) where

import Control.Exception
import Control.Monad (forM, forM_, unless)
import Data.IORef
import Data.List (isInfixOf)
import Data.Text (Text)
import qualified Data.ByteString as BS
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Directory
import System.Exit (exitFailure)
import System.FilePath (takeDirectory, (</>))
import System.IO (hClose, openTempFile)

data Test = Test String ((String -> IO ()) -> IO ())

-- | Assertions inside a test receive the reporter.
type Report = String -> IO ()

group :: String -> [Test] -> [Test]
group name tests = [Test (name ++ " / " ++ label) body | Test label body <- tests]

test :: String -> (Report -> IO ()) -> Test
test = Test

check :: Report -> String -> Bool -> IO ()
check report message ok = unless ok (report message)

equal :: (Eq a, Show a) => Report -> String -> a -> a -> IO ()
equal report message expected actual = unless (expected == actual) (report (message ++ "\n      expected: " ++ show expected ++ "\n      actual:   " ++ show actual))

contains, excludes :: Report -> Text -> Text -> IO ()
contains report needle text = unless (T.isInfixOf needle text) (report ("missing " ++ show needle ++ " in:\n" ++ T.unpack (indent text)))
excludes report needle text = unless (not (T.isInfixOf needle text)) (report ("unexpected " ++ show needle ++ " in:\n" ++ T.unpack (indent text)))

indent :: Text -> Text
indent = T.unlines . map ("      | " <>) . T.lines

runTests :: [String] -> [Test] -> IO ()
runTests wanted every = do
  let tests = [t | t@(Test name _) <- every, null wanted || any (`isInfixOf` name) wanted]
  results <- forM tests $ \(Test name body) -> do
    failures <- newIORef []
    outcome <- try (body (\message -> modifyIORef failures (message :)))
    found <- reverse <$> readIORef failures
    let problems = found ++ either (\e -> ["exception: " ++ show (e :: SomeException)]) (const []) outcome
    putStrLn ((if null problems then "ok    " else "FAIL  ") ++ name)
    forM_ problems (putStrLn . ("    " ++))
    pure (null problems)
  putStrLn (show (length (filter id results)) ++ " of " ++ show (length results) ++ " tests passed")
  unless (and results) exitFailure

withProject :: [(FilePath, Text)] -> (FilePath -> IO a) -> IO a
withProject files action = bracket create removePathForcibly $ \root -> mapM_ (uncurry (write root)) files >> action root
  where
    create = do
      temporary <- getTemporaryDirectory
      (path, opened) <- openTempFile temporary "liston-test"
      hClose opened >> removeFile path >> createDirectory path
      canonicalizePath path

write :: FilePath -> FilePath -> Text -> IO ()
write root path content = createDirectoryIfMissing True (takeDirectory (root </> path)) >> BS.writeFile (root </> path) (TE.encodeUtf8 content)
