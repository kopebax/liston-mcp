-- | The MCP conversation over pipes, project detection and the command line.
module ServerSpec (serverTests) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar
import Control.Exception (finally)
import qualified Data.Aeson as A
import Data.Aeson (object, (.=))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Harness
import Liston.Index.Project
import Liston.Index.Service (newIndexer)
import Liston.MCP.Tools
import Liston.Runtime.Options
import Liston.Runtime.Server
import System.Directory
import System.FilePath ((</>))
import System.IO
import System.Process (createPipe)

-- | Send lines, close the input and collect every answer.
converse :: FilePath -> [Text] -> IO [Text]
converse root messages = do
  (input, toServer) <- createPipe
  (fromServer, output) <- createPipe
  indexer <- newIndexer
  finished <- newEmptyMVar
  _ <- forkIO (serveOn input output (ToolEnv indexer root) `finally` (hClose output >> putMVar finished ()))
  BS.hPut toServer (TE.encodeUtf8 (T.unlines messages)) >> hClose toServer
  answers <- BS.hGetContents fromServer
  takeMVar finished
  pure (T.lines (TE.decodeUtf8 answers))

rpc :: Int -> Text -> A.Value -> Text
rpc ident method params = TE.decodeUtf8 (BL.toStrict (A.encode (object ["jsonrpc" .= ("2.0" :: Text), "id" .= ident, "method" .= method, "params" .= params])))

-- | The answer to one request; answers may arrive in any order.
answerTo :: Int -> [Text] -> Text
answerTo ident answers = T.unlines [a | a <- answers, T.isInfixOf ("\"id\":" <> T.pack (show ident) <> ",") a || T.isInfixOf ("\"id\":" <> T.pack (show ident) <> "}") a]

serverTests :: [Test]
serverTests = group "server"
  [ test "lifecycle" $ \r -> do
      answers <- converse "/"
        [ rpc 1 "initialize" (object ["protocolVersion" .= ("2025-06-18" :: Text)]), "{\"jsonrpc\":\"2.0\",\"method\":\"notifications/initialized\"}", ""
        , rpc 2 "initialize" (object ["protocolVersion" .= ("1999-01-01" :: Text)]), rpc 3 "tools/list" (object []), rpc 4 "resources/list" (object []), rpc 5 "ping" (object []), "{" ]
      equal r "one answer per request" 6 (length answers)
      contains r "\"protocolVersion\":\"2025-06-18\"" (answerTo 1 answers)
      contains r "\"protocolVersion\":\"2025-11-25\"" (answerTo 2 answers)
      contains r "\"name\":\"get_edit_context\"" (answerTo 3 answers)
      contains r "-32601" (answerTo 4 answers)
      contains r "\"result\":{}" (answerTo 5 answers)
      contains r "-32700" (T.unlines answers)
  , test "tool calls on the current project" $ \r -> withProject [("a.py", "def zażółć(): pass\n")] $ \root -> do
      let call ident name arguments = rpc ident "tools/call" (object ["name" .= (name :: Text), "arguments" .= arguments])
      answers <- converse root [call 1 "search_symbols" (object ["query" .= ("zażółć" :: Text)]), call 2 "search_symbols" (object []), call 3 "nope" (object [])]
      contains r "a.py:1" (answerTo 1 answers) >> contains r "\"isError\":false" (answerTo 1 answers)
      contains r "\"isError\":true" (answerTo 2 answers)
      contains r "-32602" (answerTo 3 answers)
  , test "project detection" $ \r -> withProject [("repo/.git/HEAD", ""), ("repo/deep/er/a.py", ""), ("plain/a.py", "")] $ \root -> do
      currentProject (root </> "repo/deep/er") >>= equal r "enclosing repository" (root </> "repo", True)
      currentProject (root </> "plain") >>= equal r "plain directory" (root </> "plain", False)
      home <- getHomeDirectory >>= canonicalizePath
      currentProject home >>= equal r "home" (home, False)
  , test "options" $ \r -> do
      equal r "no arguments" (Right (Serve Nothing)) (parseCommand [])
      equal r "root" (Right (Serve (Just "/p"))) (parseCommand ["--root", "/p"])
      equal r "install" (Right Install) (parseCommand ["install"])
      check r "unknown" (all (either (const True) (const False) . parseCommand) [["--port", "1"], ["--root"], ["--daemon"]])
  ]
