-- | Ranked symbol search.
module Liston.Query.Search (searchSymbols, parseKind) where

import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Ord (Down(..))
import Data.Text (Text)
import qualified Data.Text as T
import Liston.Core.Text
import Liston.Core.Types
import Liston.Query.Graph

parseKind :: Text -> Either Text (GraphNode -> Bool)
parseKind raw = case lookup wanted aliases of
  Just kinds -> Right ((`elem` kinds) . nodeKind)
  Nothing -> Left ("Unsupported symbol kind '" <> raw <> "'. Use one of: " <> T.intercalate ", " (map fst aliases) <> ".")
  where
    wanted = T.filter (`notElem` ("_- " :: String)) (T.toLower raw)
    aliases =
      [ ("function", [FunctionSymbol]), ("method", [MethodSymbol]), ("class", [ClassSymbol]), ("interface", [InterfaceSymbol]), ("struct", [StructSymbol])
      , ("enum", [EnumSymbol]), ("trait", [TraitSymbol]), ("type", [TypeSymbol, ClassSymbol, InterfaceSymbol, StructSymbol, EnumSymbol, TraitSymbol])
      , ("field", [FieldSymbol]), ("constant", [ConstantSymbol]), ("module", [ModuleSymbol]), ("package", [PackageSymbol]), ("instance", [TypeClassInstanceSymbol])
      , ("table", [TableSymbol]), ("view", [ViewSymbol]), ("procedure", [ProcedureSymbol]), ("column", [ColumnSymbol]), ("trigger", [TriggerSymbol])
      , ("index", [IndexSymbol]), ("schema", [SchemaSymbol]), ("sequence", [SequenceSymbol]), ("datakey", [DataKeySymbol]), ("file", [FileSymbol])
      , ("localemessage", [LocaleMessageSymbol]) ]

searchSymbols :: Graph -> Text -> Maybe Text -> Int -> Either Text ([GraphNode], Text)
searchSymbols graph query kind limit = do
  allowed <- maybe (Right (const True)) parseKind kind
  let messageNodes = [ GraphNode ("locale::" <> localeMessageKey m) (localeMessageKey m) (localeMessageKey m) LocaleMessageSymbol (localeMessageFile m) row row
                         (localeMessageLocale m <> ": " <> clip 80 (localeMessageText m)) "locale" ""
                     | m <- gMessages graph, let row = maybe 1 id (localeMessageLine m) ]
      ranked = sortOn (\(score, n) -> (Down score, isTestPath (nodeFilePath n), nodeFilePath n, nodeStartLine n))
        [ (score, n) | n <- Map.elems (gNodes graph) ++ messageNodes, allowed n, Just score <- [scoreOf n] ]
      shown = map snd (take limit ranked)
      line n = "- `" <> nodeQualifiedName n <> "` — " <> kindLabel n <> ", " <> location n
        <> (if T.null (nodeSignature n) || nodeKind n == ModuleSymbol then "" else "\n  `" <> clip 140 (T.replace "`" "'" (nodeSignature n)) <> "`")
        <> (if T.null (nodeDocComment n) then "" else "\n  " <> clip 120 (nodeDocComment n))
  pure (shown, if null shown
    then "No symbols match `" <> query <> "`.\n"
    else T.unlines (("## " <> tshow (length ranked) <> " matches for `" <> query <> "`" <> (if length ranked > limit then ", showing " <> tshow limit else "")) : "" : map line shown))
  where
    needle = T.toLower (T.strip query)
    wordsWanted = identifierWords query
    scoreOf :: GraphNode -> Maybe Int
    scoreOf n
      | T.null needle = Nothing
      | name == needle || qualified == needle = Just (100 + weight)
      | T.isSuffixOf ("." <> needle) qualified = Just (90 + weight)
      | T.isPrefixOf needle name = Just (70 + weight - T.length name `div` 8)
      | T.isInfixOf needle name = Just (55 + weight - T.length name `div` 8)
      | T.isInfixOf needle qualified = Just (40 + weight)
      -- "parse config" finds parseProjectConfig and load_config with that doc.
      | not (null wordsWanted), all (`elem` nameWords) wordsWanted = Just (50 + weight)
      | length wordsWanted > 1, all matchesWord wordsWanted = Just (30 + weight)
      | T.isInfixOf needle (T.toLower (T.pack (nodeFilePath n))), nodeKind n `elem` [ModuleSymbol, FileSymbol] = Just 25
      | T.length needle > 3, T.isInfixOf needle (T.toLower (nodeDocComment n)) = Just 20
      | otherwise = Nothing
      where
        name = T.toLower (nodeName n)
        qualified = T.toLower (nodeQualifiedName n)
        nameWords = identifierWords (nodeQualifiedName n)
        docWords = identifierWords (nodeDocComment n)
        matchesWord w = let s = singular w in any (T.isPrefixOf s) nameWords || s `elem` map singular docWords
        singular w = if T.length w > 3 then maybe w id (T.stripSuffix "s" w) else w
        weight = case nodeKind n of
          FieldSymbol -> -6
          DataKeySymbol -> -10
          LocaleMessageSymbol -> -10
          ModuleSymbol -> -4
          ConstantSymbol -> -3
          _ -> 0
