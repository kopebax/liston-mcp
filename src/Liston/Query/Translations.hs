-- | Rendering of the locale audit.
module Liston.Query.Translations (translationReport) where

import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Liston.Core.Text
import Liston.Core.Types
import Liston.Query.Graph

translationReport :: Graph -> [LocaleIssue] -> Text
translationReport graph issues
  | null (gMessages graph) = "No locale catalogues were found. Liston reads gettext `.po` files and JSON files below directories such as `locales/`, `i18n/` or `lang/`.\n"
  | otherwise = T.unlines $
      [ "## Translation audit", ""
      , tshow (Set.size keys) <> " keys in " <> tshow (Map.size locales) <> " locales: " <> T.intercalate ", " [l <> " (" <> tshow c <> ")" | (l, c) <- Map.toList locales] <> "."
      , if null issues then "No problems found." else "" ]
      ++ concat [part title [i | i <- issues, localeIssueKind i == kind] | (kind, title) <- order]
  where
    keys = Set.fromList (map localeMessageKey (gMessages graph))
    locales = Map.fromListWith (+) [(localeMessageLocale m, 1 :: Int) | m <- gMessages graph]
    order =
      [ (MissingLocaleKey, "Keys used in code but never defined"), (PlaceholderMismatch, "Placeholder mismatches"), (InvalidPluralForms, "Invalid gettext plural forms")
      , (MissingTranslation, "Missing translations"), (EmptyTranslation, "Empty translations"), (DuplicateLocaleKey, "Duplicate definitions"), (UnusedTranslation, "Possibly unused keys") ]
    part _ [] = []
    part title found = ["### " <> title <> " (" <> tshow (length found) <> ")"] ++ map line (take 30 found) ++ ["- … " <> tshow (length found - 30) <> " more" | length found > 30] ++ [""]
    line i = "- `" <> clip 100 (localeIssueKey i) <> "`" <> maybe "" (\l -> " [" <> l <> "]") (localeIssueLocale i)
      <> maybe "" (\p -> " " <> T.pack p <> maybe "" ((":" <>) . tshow) (localeIssueLine i)) (localeIssueFile i) <> " — " <> localeIssueDetails i
