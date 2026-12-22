-- | MCP over standard input and output: one JSON message per line.
module Liston.Runtime.Server (serve, serveOn) where

import Control.Concurrent (forkFinally, forkIO)
import Control.Concurrent.MVar
import Control.Exception (IOException, SomeException, try)
import Control.Monad (void, when)
import qualified Data.Aeson as A
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as BL
import Data.List (find)
import Liston.Index.Project
import Liston.Index.Service
import Liston.MCP.Protocol
import Liston.MCP.Tools
import System.Directory
import System.Environment (lookupEnv)
import System.IO

-- | Runs until the client closes standard input.
serve :: Maybe FilePath -> IO ()
serve requested = do
  terminal <- hIsTerminalDevice stdin
  when terminal $ hPutStrLn stderr "Liston is waiting for an MCP client on standard input. To add it to Claude Code run: liston-mcp install"
  launched <- lookupEnv "CLAUDE_PROJECT_DIR"
  current <- getCurrentDirectory
  (root, project) <- case requested of
    Just root -> (, True) <$> makeAbsolute root
    Nothing -> currentProject (maybe current id (find (not . null) launched))
  indexer <- newIndexer
  -- Be ready before the first question. In a directory that is no project the
  -- index is only created when a tool is really used.
  when project $ void $ forkIO $ do
    outcome <- try (refresh indexer False root)
    either (\e -> hPutStrLn stderr ("Liston could not index " ++ root ++ ": " ++ show (e :: SomeException))) (const (pure ())) outcome
  serveOn stdin stdout (ToolEnv indexer root)

-- | Requests run side by side, so a ping is answered while a project is being
-- indexed. At the end of input the pending answers are still delivered.
serveOn :: Handle -> Handle -> ToolEnv -> IO ()
serveOn input output env = do
  mapM_ (`hSetBinaryMode` True) [input, output]
  hSetBuffering output (BlockBuffering Nothing)
  lock <- newMVar ()
  let write value = withMVar lock $ \_ -> BL.hPut output (A.encode value <> "\n") >> hFlush output
      loop pending = do
        line <- try (BS.hGetLine input) :: IO (Either IOException BS.ByteString)
        case line of
          Left _ -> mapM_ takeMVar pending
          Right text | BC.all (`elem` (" \t\r" :: String)) text -> loop pending
          Right text -> do
            finished <- newEmptyMVar
            _ <- forkFinally (answer text >>= mapM_ write) (const (putMVar finished ()))
            running <- filterUnfinished pending
            loop (finished : running)
      answer text = either (const (pure (Just parseError))) (handleMessage env) (A.eitherDecodeStrict' text)
      filterUnfinished = fmap concat . mapM (\slot -> (\done -> [slot | done]) <$> isEmptyMVar slot)
  loop []
