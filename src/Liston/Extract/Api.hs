-- | HTTP endpoints on both sides of the wire. An endpoint is recorded as
-- @"GET /users/{}"@ with receiver @api:server@ or @api:client@, so a handler and
-- its callers meet even when they are written in different languages.
module Liston.Extract.Api (classRoute, serverEndpointEdges, clientCallEdges, normalizePath) where

import Control.Monad (forM_, when)
import Control.Monad.Reader (ask)
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Liston.Core.Text
import Liston.Core.Types
import Liston.Extract.Base
import Liston.Parser.TreeSitter

-- | Parameters, query strings and origins do not identify an endpoint.
normalizePath :: Text -> Text
normalizePath raw = case filter (not . T.null) (T.splitOn "/" path) of
  [] -> "/"
  segments -> "/" <> T.intercalate "/" (map segment segments)
  where
    noQuery = T.takeWhile (`notElem` ("?#" :: String)) raw
    path = case T.breakOn "://" noQuery of
      (_, rest) | not (T.null rest) -> T.dropWhile (/= '/') (T.drop 3 rest)
      _ -> noQuery
    segment s | T.any (`elem` ("{}<>$" :: String)) s || T.isPrefixOf ":" s = "{}"
              | otherwise = s

joinPath :: Text -> Text -> Text
joinPath prefix path = normalizePath (prefix <> "/" <> path)

-- | Annotations and decorators attached directly to a declaration.
annotationsOf :: Env -> [Node] -> [(Text, Node)]
annotationsOf env outers =
  [ (name, a)
  | outer <- outers
  , holder <- outer : childrenOf ["modifiers", "attribute_list"] outer
  , a <- childrenOf ["annotation", "marker_annotation", "attribute", "decorator"] holder
  , name <- take 1 (names a) ]
  where
    names a = case nType a of
      "decorator" -> [textOf env (fromMaybe k (field "function" k)) | k <- namedKids a]
      _ -> maybe [] (pure . textOf env) (field "name" a)

literalsOf :: Env -> Node -> [Text]
literalsOf env = mapMaybe (stringLiteral env) . filter ((`notElem` ["attribute_argument", "argument"]) . nType) . descendants

classRoute :: Env -> [Node] -> Text
classRoute env outers = fromMaybe "" (listToMaybe
  [ value | (name, a) <- annotationsOf env outers, leaf name `elem` ["RequestMapping", "Route", "Path", "Controller"], value <- take 1 (literalsOf env a) ])

leaf :: Text -> Text
leaf = T.takeWhileEnd isIdentChar

serverEndpointEdges :: Ctx -> [Node] -> Extract ()
serverEndpointEdges ctx outers = do
  env <- ask
  let found = annotationsOf env outers
      server method path at = here ctx ReferencesObject (method <> " " <> joinPath (prefixFor env) path) (Just "api:server") at
      prefixFor e = T.replace "[controller]" (controllerName ctx) (T.replace "[Controller]" (controllerName ctx) (if envLang e `elem` [Java, CSharp, TypeScript, TSX] then cxRoute ctx else ""))
      jaxPath = fromMaybe "" (listToMaybe [v | (n, a) <- found, leaf n == "Path", v <- take 1 (literalsOf env a)])
  forM_ found $ \(name, a) -> do
    let l = leaf name
        path = fromMaybe "" (listToMaybe (literalsOf env a))
        verb = T.toUpper l
    case () of
      _ | envLang env == Java, Just method <- T.stripSuffix "Mapping" l, l /= "RequestMapping" -> server (T.toUpper method) path a
        | envLang env == Java, l == "RequestMapping" -> server (fromMaybe "ANY" (listToMaybe [m | m <- verbs, T.isInfixOf ("RequestMethod." <> m) (textOf env a)])) path a
        | envLang env == Java, verb == l, verb `elem` verbs -> server verb jaxPath a
        | envLang env == CSharp, Just method <- T.stripPrefix "Http" l, T.toUpper method `elem` verbs -> server (T.toUpper method) path a
        | envLang env `elem` [TypeScript, TSX], T.toUpper l `elem` verbs, T.toTitle l == l -> server (T.toUpper l) path a
        | envLang env == Python, T.isInfixOf "." name, verb `elem` verbs, T.isPrefixOf "/" path -> server verb path a
        | envLang env == Python, l == "route", T.isPrefixOf "/" path ->
            forM_ (let ms = [m | m <- verbs, m `elem` drop 1 (literalsOf env a)] in if null ms then ["GET"] else ms) $ \m -> server m path a
        | otherwise -> pure ()

controllerName :: Ctx -> Text
controllerName ctx = maybe "" (\c -> let n = leaf c in T.toLower (fromMaybe n (T.stripSuffix "Controller" n))) (cxClass ctx)

verbs :: [Text]
verbs = ["GET", "POST", "PUT", "PATCH", "DELETE", "HEAD", "OPTIONS"]

-- | Calls such as @fetch("/x")@, @axios.get("/x")@ and @requests.post("/x")@,
-- plus router registrations such as @app.get("/x", handler)@.
clientCallEdges :: Ctx -> Node -> Extract ()
clientCallEdges ctx node = do
  env <- ask
  let t = textOf env
      arguments = maybe [] namedKids (field "arguments" node)
      callee = case nType node of
        "method_invocation" -> maybe "" t (field "object" node) <> "." <> maybe "" t (field "name" node)
        _ -> maybe "" t (field "function" node)
      name = leaf callee
      object = T.toLower (leaf (T.dropWhileEnd (== '.') (T.dropEnd (T.length name) callee)))
      path = listToMaybe arguments >>= urlLiteral env
      emit role method p = here ctx ReferencesObject (method <> " " <> normalizePath p) (Just role) node
      optionMethod = listToMaybe
        [ T.toUpper v
        | argument <- drop 1 arguments, pair <- childrenOf ["pair"] argument
        , fmap t (field "key" pair) == Just "method", Just v <- [field "value" pair >>= stringLiteral env] ]
      verb = T.toUpper name
  forM_ path $ \p -> when (T.isInfixOf "/" p) $ case () of
    _ | name `elem` ["fetch", "$fetch", "ofetch"], T.null object || object == "window" -> emit "api:client" (fromMaybe "GET" optionMethod) p
      | verb `elem` verbs, object `elem` servers, length arguments > 1 || envLang env == Go -> do
          emit "api:server" verb p
          handlers env (drop 1 arguments)
      | verb `elem` verbs, object `elem` clients || any (`T.isSuffixOf` object) ["client", "api", "http"] -> emit "api:client" verb p
      | Just method <- lookup name restTemplate, nType node == "method_invocation" -> emit "api:client" method p
      | name == "HandleFunc" || name == "Handle" -> emit "api:server" "ANY" (T.unwords (drop (length (T.words p) - 1) (T.words p))) >> handlers env (drop 1 arguments)
      | otherwise -> pure ()
  where
    servers = ["app", "router", "server", "express", "route", "routes", "r", "mux", "fastify", "e", "g"]
    clients = ["axios", "requests", "httpx", "http", "$http", "ky", "got", "superagent", "session", "client", "request", "api"]
    restTemplate = [("getForObject", "GET"), ("getForEntity", "GET"), ("postForObject", "POST"), ("postForEntity", "POST"), ("exchange", "ANY")]
    -- The registered handler runs when the endpoint is hit.
    handlers env = mapM_ $ \h -> when (nType h == "identifier") $ here ctx ReferencesObject (textOf env h) (Just "value") h

-- | Template literals keep their static shape: @`/users/${id}`@ is @/users/{}@.
urlLiteral :: Env -> Node -> Maybe Text
urlLiteral env node = case stringLiteral env node of
  Just value -> Just value
  Nothing
    | nType node == "template_string" -> Just (relative (T.dropAround (== '`') (T.concat (pieces (textOf env node)))))
    | nType node == "string", T.isPrefixOf "f" (textOf env node) -> Just (relative (T.dropAround (`elem` ("\"'" :: String)) (T.drop 1 (textOf env node))))
    | otherwise -> Nothing
  where
    pieces raw = case T.breakOn "${" raw of
      (before, rest) | T.null rest -> [before]
                     | otherwise -> before : "{}" : pieces (T.drop 1 (T.dropWhile (/= '}') rest))
    -- A leading interpolation is the base URL.
    relative url | T.isPrefixOf "{" url = T.drop 1 (T.dropWhile (/= '}') url)
                 | otherwise = url
