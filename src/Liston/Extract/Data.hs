-- | Structured data files: JSON, YAML and TOML keys, and locale catalogues.
module Liston.Extract.Data (extractJson, extractKeyFile, extractPo, localeForPath) where

import qualified Data.ByteString as BS
import Data.Char (isAlphaNum, isAsciiLower, isSpace)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import Liston.Core.Types
import Liston.Data.PO (parsePO)
import Liston.Data.Placeholders (extractPlaceholders)
import Liston.Extract.Base
import Liston.Parser.TreeSitter
import System.FilePath (splitDirectories, takeBaseName, takeDirectory, takeFileName)

-- | Data dumps would drown the code graph, so only the shape near the top of a
-- document is indexed.
maxKeys, maxDepth :: Int
maxKeys = 1500
maxDepth = 6

-- | The locale a catalogue belongs to, judged by the conventional layouts:
-- @locales/en.json@, @locales/en/common.json@, @locale/pl/LC_MESSAGES/x.po@.
localeForPath :: FilePath -> Maybe Text
localeForPath path
  | "LC_MESSAGES" `elem` directories = lastMaybe (takeWhile (/= "LC_MESSAGES") directories)
  | afterLocaleDir = firstCode (reverse (stem : map T.pack (drop 1 (dropWhile (`notElem` localeDirs) directories))) )
  | otherwise = Nothing
  where
    directories = splitDirectories (takeDirectory path)
    stem = T.takeWhile (/= '.') (T.pack (takeFileName path))
    afterLocaleDir = any (`elem` localeDirs) directories
    localeDirs = ["locales", "locale", "i18n", "lang", "langs", "languages", "translations", "messages", "_locales", "po", "intl"]
    firstCode codes = case filter isCode codes of
      (c : _) -> Just c
      [] -> Nothing
    lastMaybe xs = if null xs then Nothing else Just (T.pack (last xs))
    isCode value =
      let (language, region) = T.break (`elem` ("-_" :: String)) value
      in T.length language `elem` [2, 3] && T.all isAsciiLower language
           && (T.null region || (T.length region >= 3 && T.length region <= 5 && T.all isAlphaNum (T.drop 1 region)))

fileNode :: FilePath -> Text -> BS.ByteString -> GraphNode
fileNode path language source =
  makeNode path language (moduleId path) name name FileSymbol (1, max 1 (BS.count 10 source)) (language <> " file") ""
  where name = T.pack (takeFileName path)

keyGraph :: FilePath -> Text -> BS.ByteString -> [(Text, Int, Int, Text)] -> Extracted
keyGraph path language source keys = Extracted (fileNode path language source : nodes) edges []
  where
    unique = Map.toList (Map.fromListWith (\_ first -> first) [(key, (start, end, value)) | (key, start, end, value) <- take maxKeys keys])
    ident key = T.pack path <> "::" <> key
    nodes =
      [ makeNode path language (ident key) (T.takeWhileEnd (/= '.') key) key DataKeySymbol (start, end) value ""
      | (key, (start, end, value)) <- unique ]
    edges =
      [ GraphEdge (moduleId path) key (Just (ident key)) DefinesDataKey path start Nothing Exact
      | (key, (start, _, _)) <- unique ]

extractJson :: FilePath -> BS.ByteString -> IO (Either Text Extracted)
extractJson path source = fmap extract <$> parseJson source
  where
    env = Env JavaScript path source
    t = textOf env
    extract root = case localeForPath path of
      Just locale | isJust (childOf ["object"] root) ->
        (keyGraph path "json" source []) { exMessages = concatMap (messages locale "") (nKids root) }
      _ -> keyGraph path "json" source (concatMap (keys (1 :: Int) "") (nKids root))
    keyOf pair = T.dropAround (== '"') . t <$> field "key" pair
    under prefix key = if T.null prefix then key else prefix <> "." <> key
    keys depth prefix node
      | depth > maxDepth = []
      | nType node == "object" = concat
          [ (full, nRow pair, nEndRow pair, scalar value) : keys (depth + 1) full value
          | pair <- childrenOf ["pair"] node, Just key <- [keyOf pair], Just value <- [field "value" pair]
          , let full = under prefix key ]
      -- Elements of one array share a shape; indexes are not identities.
      | nType node == "array" = concatMap (keys (depth + 1) prefix) (take 20 (namedKids node))
      | otherwise = []
    scalar value
      | nType value `elem` ["object", "array"] = nType value
      | otherwise = T.take 80 (t value)
    messages locale prefix node = concat
      [ case nType value of
          "object" -> messages locale full value
          "string" -> let body = T.dropAround (== '"') (t value) in
            [LocaleMessage full Nothing Nothing locale body [] (extractPlaceholders body) path (Just (nRow pair))]
          _ -> []
      | pair <- childrenOf ["pair"] node, Just key <- [keyOf pair], Just value <- [field "value" pair]
      , let full = under prefix key ]

extractPo :: FilePath -> Text -> BS.ByteString -> Extracted
extractPo path content source =
  (keyGraph path "gettext" source []) { exMessages = parsePO path (maybe (T.pack (takeBaseName path)) id (localeForPath path)) content }

-- | YAML and TOML keys with their full path. This reads the block structure
-- only; flow collections and block scalars are treated as values.
extractKeyFile :: Text -> FilePath -> Text -> BS.ByteString -> Extracted
extractKeyFile language path content source =
  keyGraph path language source ((if language == "toml" then tomlKeys else yamlKeys) (zip [1 ..] (T.lines content)))

yamlKeys :: [(Int, Text)] -> [(Text, Int, Int, Text)]
yamlKeys = go [] Nothing
  where
    go _ _ [] = []
    go stack scalarIndent ((row, raw) : rest)
      | T.null body || T.isPrefixOf "#" body = go stack scalarIndent rest
      | Just limit <- scalarIndent, indent > limit = go stack scalarIndent rest
      | body `elem` ["---", "..."] = go [] Nothing rest
      | Just (key, value) <- keyValue item =
          let parents = dropWhile ((>= itemIndent) . fst) stack
              full = T.intercalate "." (reverse (key : map snd parents))
              opensScalar = any (`T.isPrefixOf` value) ["|", ">"]
              here' = [(full, row, row, T.take 80 value) | length parents < maxDepth]
          in here' ++ go ((itemIndent, key) : parents) (if opensScalar then Just itemIndent else Nothing) rest
      | otherwise = go stack Nothing rest
      where
        indent = T.length (T.takeWhile (== ' ') raw)
        body = T.strip raw
        -- "- name: x" nests its keys deeper than the dash.
        (itemIndent, item) = dash indent body
    dash column body = case T.stripPrefix "- " body of
      Just inner -> let gap = T.length (T.takeWhile (== ' ') inner) in dash (column + 2 + gap) (T.stripStart inner)
      Nothing -> (column, body)

    keyValue entry = case T.uncons entry of
      Just (quote, inner) | quote `elem` ("\"'" :: String) ->
        let (key, rest) = T.break (== quote) inner
        in case T.stripPrefix ":" (T.drop 1 rest) of
             Just value | separated value -> Just (key, T.strip value)
             _ -> Nothing
      Just (c, _) | c `notElem` ("[{&*!|>%@`" :: String) ->
        let (key, rest) = T.breakOn ":" entry
        in case T.stripPrefix ":" rest of
             Just value | separated value, not (T.null key), not (T.any isSpace (T.strip key)) -> Just (T.strip key, stripComment (T.strip value))
             _ -> Nothing
      _ -> Nothing
    separated value = T.null value || isSpace (T.head value)
    stripComment = fst . T.breakOn " #"

tomlKeys :: [(Int, Text)] -> [(Text, Int, Int, Text)]
tomlKeys = go "" False
  where
    go _ _ [] = []
    go table inString ((row, raw) : rest)
      | inString = go table (not (odd (quotes raw))) rest
      | T.null body || T.isPrefixOf "#" body = go table False rest
      | T.isPrefixOf "[" body, T.isInfixOf "]" body, not (T.isInfixOf "=" (T.takeWhile (/= ']') body)) =
          let name = clean (T.takeWhile (/= ']') (T.dropWhile (== '[') body))
          in (name, row, row, "table") : go name False rest
      | (key, value) <- T.breakOn "=" body, not (T.null value), validKey (T.strip key) =
          let full = if T.null table then clean key else table <> "." <> clean key
          in (full, row, row, T.take 80 (T.strip (T.drop 1 value))) : go table (odd (quotes raw)) rest
      | otherwise = go table (odd (quotes raw)) rest
      where body = T.strip raw
    quotes line = T.count "\"\"\"" line + T.count "'''" line
    clean = T.intercalate "." . map (T.dropAround (`elem` ("\"' " :: String))) . T.splitOn "." . T.strip
    validKey key = not (T.null key) && T.all (\c -> isAlphaNum c || c `elem` ("_-.\"' " :: String)) key
