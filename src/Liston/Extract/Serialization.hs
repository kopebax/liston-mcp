-- | Names that fields get on the wire: JSON tags, Serde, Jackson,
-- System.Text.Json and Pydantic aliases.
module Liston.Extract.Serialization (serializationEdges) where

import Control.Monad (forM_, unless)
import Control.Monad.Reader (ask)
import Data.Char (isUpper, toLower, toUpper)
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Liston.Core.Types
import Liston.Extract.Base
import Liston.Parser.TreeSitter

-- | @serializationEdges qualifiedType declaration attributes@
serializationEdges :: Text -> Node -> [Node] -> Extract ()
serializationEdges owner node attributes = do
  env <- ask
  let t = textOf env
      define fieldName key at = unless (T.null key || key == "-") $
        edgeFrom (T.pack (envPath env) <> "::" <> owner <> "." <> fieldName) DefinesDataKey key (Just "wire") at
      members = concatMap nKids (concatMap (childrenOf ["field_declaration_list", "class_body", "declaration_list", "block"]) (node : nKids node))
      literalsIn n = [value | part <- descendants n, Just value <- [stringLiteral env part]]
      annotated names n = listToMaybe
        [ value
        | a <- descendants n, nType a `elem` ["annotation", "attribute"]
        , fmap t (field "name" a) `elem` map Just names
        , value <- take 1 (literalsIn a) ]
  case envLang env of
    Go -> forM_ [m | m <- members, nType m == "field_declaration"] $ \m ->
      forM_ ((,) <$> (t <$> field "name" m) <*> (field "tag" m >>= goTag . t)) $ \(name, key) -> define name key m
    Rust | any (\a -> any (`T.isInfixOf` t a) ["Serialize", "Deserialize"]) attributes -> do
      let policy = listToMaybe (mapMaybe (serde "rename_all" . t) attributes)
      forM_ (withAttributes members) $ \(m, own) -> forM_ (t <$> field "name" m) $ \name ->
        define name (maybe (maybe name (`rename` name) policy) id (listToMaybe (mapMaybe (serde "rename" . t) own))) m
    Java -> forM_ [m | m <- members, nType m == "field_declaration"] $ \m ->
      forM_ ((,) <$> (field "declarator" m >>= field "name") <*> annotated ["JsonProperty", "SerializedName", "Column"] m) $ \(name, key) -> define (t name) key m
    CSharp -> forM_ [m | m <- members, nType m == "property_declaration"] $ \m ->
      forM_ ((,) <$> field "name" m <*> annotated ["JsonPropertyName", "JsonProperty", "DataMember"] m) $ \(name, key) -> define (t name) key m
    Python -> forM_ [a | m <- members, nType m == "expression_statement", a <- childrenOf ["assignment"] m] $ \a ->
      forM_ ((,) <$> field "left" a <*> field "right" a) $ \(name, value) ->
        forM_ (take 1 [v | k <- descendants value, nType k == "keyword_argument", fmap t (field "name" k) `elem` [Just "alias", Just "serialization_alias"], Just v <- [field "value" k >>= stringLiteral env]]) $ \key -> define (t name) key a
    _ -> pure ()

withAttributes :: [Node] -> [(Node, [Node])]
withAttributes = go []
  where
    go _ [] = []
    go pending (n : rest)
      | nType n == "attribute_item" = go (n : pending) rest
      | nType n == "field_declaration" = (n, pending) : go [] rest
      | otherwise = go pending rest

goTag :: Text -> Maybe Text
goTag tag = case T.breakOn "json:\"" tag of
  (_, rest) | not (T.null rest) -> Just (T.takeWhile (`notElem` ("\"," :: String)) (T.drop 6 rest))
  _ -> Nothing

serde :: Text -> Text -> Maybe Text
serde key attribute
  | not (T.isInfixOf "serde" attribute) = Nothing
  | otherwise = listToMaybe
      [ T.takeWhile (/= '"') (T.drop 1 (T.dropWhile (/= '"') rest))
      | piece <- drop 1 (T.splitOn key attribute)
      , let rest = T.stripStart piece, T.isPrefixOf "=" rest ]

rename :: Text -> Text -> Text
rename policy name = case policy of
  "camelCase" -> lowerFirst pascal
  "PascalCase" -> pascal
  "SCREAMING_SNAKE_CASE" -> T.toUpper name
  "kebab-case" -> T.replace "_" "-" name
  "lowercase" -> T.toLower name
  "UPPERCASE" -> T.toUpper name
  _ -> name
  where
    pascal = T.concat (map upperFirst (T.splitOn "_" name))
    upperFirst w = maybe "" (\(c, r) -> T.cons (toUpper c) r) (T.uncons w)
    lowerFirst w = maybe "" (\(c, r) -> if isUpper c then T.cons (toLower c) r else w) (T.uncons w)
