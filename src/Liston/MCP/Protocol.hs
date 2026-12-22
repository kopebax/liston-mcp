-- | The MCP messages, independent of how they travel.
module Liston.MCP.Protocol (handleMessage, parseError) where

import qualified Data.Aeson as A
import Data.Aeson (Value, object, (.=))
import qualified Data.Aeson.KeyMap as KM
import Data.Text (Text)
import Liston.Core.Version
import Liston.MCP.Tools

supportedVersions :: [Text]
supportedVersions = ["2025-11-25", "2025-06-18", "2025-03-26", "2024-11-05"]

-- | 'Nothing' for notifications and responses, which are only acknowledged.
handleMessage :: ToolEnv -> Value -> IO (Maybe Value)
handleMessage env = \case
  A.Object message
    | KM.lookup "jsonrpc" message /= Just (A.String "2.0") -> pure (Just (rpcError (ident message) (-32600) "Invalid Request"))
    | Just (A.String method) <- KM.lookup "method" message -> case KM.lookup "id" message of
        Nothing -> pure Nothing
        Just requestId | validId requestId -> Just <$> dispatch requestId method (KM.lookup "params" message)
                       | otherwise -> pure (Just (rpcError A.Null (-32600) "Invalid Request"))
    | KM.member "result" message || KM.member "error" message -> pure Nothing
    | otherwise -> pure (Just (rpcError (ident message) (-32600) "Invalid Request"))
  _ -> pure (Just (rpcError A.Null (-32600) "Invalid Request"))
  where
    ident message = maybe A.Null (\i -> if validId i then i else A.Null) (KM.lookup "id" message)
    validId = \case { A.String _ -> True; A.Number _ -> True; _ -> False }
    result requestId value = object ["jsonrpc" .= ("2.0" :: Text), "id" .= requestId, "result" .= (value :: Value)]
    dispatch requestId method params = case (method, params) of
      ("initialize", _) -> pure (result requestId (initialize params))
      ("ping", _) -> pure (result requestId (object []))
      ("tools/list", _) -> pure (result requestId (object ["tools" .= toolDefinitions]))
      ("tools/call", Just (A.Object p)) | Just (A.String name) <- KM.lookup "name" p -> case KM.lookup "arguments" p of
        _ | name `notElem` toolNames -> pure (rpcError requestId (-32602) ("Unknown tool: " <> name))
        Nothing -> call requestId name KM.empty
        Just A.Null -> call requestId name KM.empty
        Just (A.Object arguments) -> call requestId name arguments
        Just _ -> pure (rpcError requestId (-32602) "arguments must be an object")
      ("tools/call", _) -> pure (rpcError requestId (-32602) "tools/call needs a tool name")
      _ -> pure (rpcError requestId (-32601) ("Method not found: " <> method))
    call requestId name arguments = do
      outcome <- callTool env name arguments
      let (failed, body) = either ((,) True) ((,) False) outcome
      pure (result requestId (object ["content" .= [object ["type" .= ("text" :: Text), "text" .= body]], "isError" .= failed]))
    initialize params =
      let requested = case params of { Just (A.Object p) | Just (A.String v) <- KM.lookup "protocolVersion" p -> v; _ -> "" }
      in object
        [ "protocolVersion" .= (if requested `elem` supportedVersions then requested else head' supportedVersions)
        , "capabilities" .= object ["tools" .= object []]
        , "serverInfo" .= object ["name" .= ("liston" :: Text), "title" .= ("Liston" :: Text), "version" .= version]
        , "instructions" .= instructions ]
    head' = foldr const ""

instructions :: Text
instructions = "Liston is a local index of the code and data in a project. It works on the current project; pass project_path only for a different one. Before editing a symbol call get_edit_context; before renaming or deleting one call check_rename_or_delete; after changes call get_diff_impact. Answers mark links that rest on a name match as probable: verify those."

parseError :: Value
parseError = rpcError A.Null (-32700) "Parse error"

rpcError :: Value -> Int -> Text -> Value
rpcError requestId code message = object ["jsonrpc" .= ("2.0" :: Text), "id" .= requestId, "error" .= object ["code" .= code, "message" .= message]]
