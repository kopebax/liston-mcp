-- | Interpolation placeholders in translations: printf, @{name}@, @{{name}}@ and
-- ICU arguments.
module Liston.Data.Placeholders (extractPlaceholders) where

import Data.Char (isAlphaNum, isDigit)
import Data.List (sort)
import Data.Text (Text)
import qualified Data.Text as T

-- | Sorted, without duplicates: plural forms may repeat or reorder arguments.
extractPlaceholders :: Text -> [Text]
extractPlaceholders = dedupe . sort . go
  where
    dedupe (a : b : rest) | a == b = dedupe (b : rest)
    dedupe (a : rest) = a : dedupe rest
    dedupe [] = []
    go input = case T.uncons (T.dropWhile (`notElem` ("%{" :: String)) input) of
      Nothing -> []
      Just ('%', rest)
        | Just more <- T.stripPrefix "%" rest -> go more
        | Just (token, more) <- printf rest -> token : go more
        | otherwise -> go rest
      Just (_, rest)
        | Just inner <- T.stripPrefix "{" rest ->
            let (name, more) = T.breakOn "}}" inner in ["{{" <> T.strip name <> "}}" | not (T.null more)] ++ go (T.drop 2 more)
        | otherwise ->
            let (inside, more) = balanced rest
                name = T.strip (T.takeWhile (/= ',') inside)
            in ["{" <> name <> "}" | T.all (\c -> isAlphaNum c || c `elem` ("_.$" :: String)) name] ++ go more
    balanced text = walk (0 :: Int) 0 text
      where
        walk depth index remaining = case T.uncons remaining of
          Nothing -> (text, "")
          Just ('}', more) | depth == 0 -> (T.take index text, more)
                           | otherwise -> walk (depth - 1) (index + 1) more
          Just ('{', more) -> walk (depth + 1) (index + 1) more
          Just (_, more) -> walk depth (index + 1) more
    -- The space flag is legal in C but "100% of" is far more common in prose.
    printf rest
      | Just named <- T.stripPrefix "(" rest, (name, close) <- T.breakOn ")" named, not (T.null close)
      , Just (c, more) <- T.uncons (T.dropWhile isDigit (T.drop 1 close)), c `elem` ("sdifr" :: String) = Just ("%(" <> name <> ")" <> T.singleton c, more)
      | otherwise =
          let (flags, tailText) = T.span (\c -> isDigit c || c `elem` ("$-+#.*hlLzjt" :: String)) rest
          in case T.uncons tailText of
               Just (c, more) | c `elem` ("diouxXfFeEgGcrsa@" :: String) -> Just ("%" <> flags <> T.singleton c, more)
               _ -> Nothing
