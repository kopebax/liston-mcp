-- | Consistency checks between translation keys in code and locale catalogues.
module Liston.Data.LocaleAudit (LocaleUsage(..), auditLocale, resolveLocaleKey, baseKey) where

import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Liston.Core.Text
import Liston.Core.Types
import Liston.Data.Placeholders (extractPlaceholders)

data LocaleUsage = LocaleUsage
  { localeUsageKey :: Text   -- ^ a trailing @*@ marks a dynamic key prefix
  , localeUsageFile :: FilePath
  , localeUsageLine :: Int
  } deriving (Eq, Show)

-- | i18next stores plural variants as @key_one@, @key_other@…; code uses @key@.
baseKey :: Text -> Text
baseKey key = fromMaybe key (listToMaybe (mapMaybe (`T.stripSuffix` key) ["_zero", "_one", "_two", "_few", "_many", "_other", "_plural"]))

-- | The defined key a call refers to, looking through namespaces and plurals.
resolveLocaleKey :: Set.Set Text -> Text -> Maybe Text
resolveLocaleKey defined key = listToMaybe (filter (`Set.member` defined) [key, withoutNamespace])
  where withoutNamespace = let (_, rest) = T.breakOn ":" key in if T.null rest then key else T.drop 1 rest

auditLocale :: [LocaleUsage] -> [LocaleMessage] -> [LocaleIssue]
auditLocale usages messages
  -- Without any catalogue a call named t() or _() says nothing about i18n.
  | null messages = []
  | otherwise = missingKeys ++ missingTranslations ++ mismatches ++ sourceMismatches ++ duplicates ++ empties ++ unused
  where
    issue kind message = LocaleIssue kind (localeMessageKey message) (Just (localeMessageLocale message)) (Just (localeMessageFile message)) (localeMessageLine message)
    defined = Set.fromList (concat [[localeMessageKey m, baseKey (localeMessageKey m)] | m <- messages])
    (dynamic, static) = (filter (T.isSuffixOf "*" . localeUsageKey) usages, filter (not . T.isSuffixOf "*" . localeUsageKey) usages)
    prefixes = map (T.dropEnd 1 . localeUsageKey) dynamic
    used = Set.fromList (mapMaybe (resolveLocaleKey defined . localeUsageKey) static)

    missingKeys =
      [ LocaleIssue MissingLocaleKey key Nothing (Just (localeUsageFile usage)) (Just (localeUsageLine usage))
          "Used in code but not defined in any locale."
      | (key, usage) <- Map.toAscList (Map.fromListWith (\_ first -> first) [(localeUsageKey u, u) | u <- static])
      , resolveLocaleKey defined key == Nothing ]

    unused =
      [ issue UnusedTranslation message "No static use found; it may still be built dynamically."
      | message <- Map.elems (Map.fromListWith (\_ first -> first) [(localeMessageKey m, m) | m <- messages])
      , let key = localeMessageKey message
      , Set.notMember key used, Set.notMember (baseKey key) used
      , not (any (`T.isPrefixOf` key) prefixes) ]

    identity m = (baseKey (localeMessageKey m), localeMessageContext m)
    byIdentity = Map.fromListWith (flip (++)) [(identity m, [m]) | m <- messages]
    allLocales = Set.fromList (map localeMessageLocale messages)

    missingTranslations =
      [ LocaleIssue MissingTranslation key (Just locale) Nothing Nothing
          ("Defined for " <> T.intercalate ", " (Set.toList present) <> maybe "" (" in context " <>) context <> " but not for this locale.")
      | ((key, context), definitions) <- Map.toAscList byIdentity
      , let present = Set.fromList (map localeMessageLocale definitions)
      , locale <- Set.toAscList (allLocales `Set.difference` present) ]

    -- Compared per exact key: plural variants may legitimately differ.
    mismatches =
      [ issue PlaceholderMismatch other ("Placeholders " <> render (localeMessagePlaceholders other) <> " differ from "
          <> render (localeMessagePlaceholders baseline) <> " in " <> T.pack (localeMessageFile baseline) <> ".")
      | definitions <- Map.elems (Map.fromListWith (flip (++)) [((localeMessageKey m, localeMessageContext m), [m]) | m <- messages, translated m])
      , baseline : rest <- [sortOn (\m -> (localeMessageLocale m /= "en", localeMessageLocale m)) definitions]
      , other <- rest
      , localeMessagePlaceholders baseline /= localeMessagePlaceholders other ]

    -- Gettext keys are source text, so the key itself fixes the placeholders.
    sourceMismatches =
      [ issue PlaceholderMismatch message ("Form " <> tshow index <> " has placeholders " <> render found <> ", the source text has " <> render expected <> ".")
      | message <- messages, not (null (localeMessagePluralForms message))
      , (index, form) <- zip [0 :: Int ..] (localeMessagePluralForms message), not (T.null (T.strip form))
      , let expected = extractPlaceholders (fromMaybe (localeMessageKey message) (localeMessagePluralKey message))
            found = extractPlaceholders form
            isPlural = isJust (localeMessagePluralKey message)
      , found /= expected
      -- "One file" may drop the count in a singular form.
      , not (isPlural && index == 0 && all (`elem` expected) found) ]

    duplicates =
      [ issue DuplicateLocaleKey duplicate ("Already defined at line " <> maybe "?" tshow (localeMessageLine first) <> " of the same file.")
      | first : rest <- Map.elems (Map.fromListWith (flip (++)) [((localeMessageFile m, localeMessageLocale m, localeMessageKey m, localeMessageContext m), [m]) | m <- messages])
      , duplicate <- rest ]

    empties =
      [ issue EmptyTranslation message "The translation is empty." | message <- messages, not (translated message) ]
    translated message
      | null (localeMessagePluralForms message) = not (T.null (T.strip (localeMessageText message)))
      | otherwise = not (any (T.null . T.strip) (localeMessagePluralForms message))

    render [] = "(none)"
    render names = T.intercalate ", " names
