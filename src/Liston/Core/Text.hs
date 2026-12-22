-- | Small text helpers shared by extraction and the query tools.
module Liston.Core.Text
  ( tshow
  , isIdentChar
  , hasWord
  , squash
  , clip
  , identifierWords
  , estimateTokens
  , readTextFile
  ) where

import Control.Exception (IOException, try)
import qualified Data.ByteString as BS
import Data.Char (isAlphaNum, isLower, isUpper, toLower)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)

tshow :: Show a => a -> Text
tshow = T.pack . show

isIdentChar :: Char -> Bool
isIdentChar c = isAlphaNum c || c == '_' || c == '$'

-- | Whole-identifier search: @hasWord "id" "width"@ is False.
hasWord :: Text -> Text -> Bool
hasWord needle haystack
  | T.null needle = False
  | otherwise = go Nothing haystack
  where
    go previous rest =
      let (before, match) = T.breakOn needle rest
          after = T.drop (T.length needle) match
          left = maybe previous (Just . snd) (T.unsnoc before)
          right = fst <$> T.uncons after
          free = maybe True (not . isIdentChar)
      in not (T.null match) && ((free left && free right) || go (Just (T.last needle)) after)

-- | Collapse all whitespace runs to single spaces.
squash :: Text -> Text
squash = T.unwords . T.words

clip :: Int -> Text -> Text
clip limit text
  | T.length text <= limit = text
  | otherwise = T.take (max 0 (limit - 1)) text <> "…"

-- | Split camelCase, PascalCase, snake_case and punctuation into lowercase words.
identifierWords :: Text -> [Text]
identifierWords = map (T.map toLower) . concatMap splitCamel . T.split (not . isAlphaNum)
  where
    splitCamel word
      | T.null word = []
      | otherwise = map T.pack (go (T.unpack word))
    go [] = []
    go (c : cs)
      | isUpper c =
          let (uppers, rest) = span isUpper cs
          in case (uppers, rest) of
               ([], _) -> let (low, more) = span (not . isUpper) rest in (c : low) : go more
               (_, next : _) | isLower next -> (c : init uppers) : go (last uppers : rest)
               _ -> let (tailPart, more) = span (not . isUpper) rest in (c : uppers ++ tailPart) : go more
      | otherwise = let (low, rest) = span (not . isUpper) (c : cs) in low : go rest

-- | The usual four-characters-per-token approximation.
estimateTokens :: Text -> Int
estimateTokens text = (T.length text + 3) `div` 4

-- | Read a file leniently as UTF-8 regardless of the process locale.
readTextFile :: FilePath -> IO (Maybe Text)
readTextFile path =
  either (\e -> const Nothing (e :: IOException)) (Just . TE.decodeUtf8With lenientDecode)
    <$> try (BS.readFile path)
