-- | Gettext catalogues.
module Liston.Data.PO (parsePO, auditPOPluralForms) where
import Data.Aeson (eitherDecodeStrict')
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Liston.Core.Types (LocaleMessage(..), LocaleIssue(..), LocaleIssueKind(..))
import Liston.Data.Placeholders (extractPlaceholders)
import Text.Read (readMaybe)

data POField = MsgIdField | MsgIdPluralField | MsgContextField | MsgStrField Int
  deriving (Eq, Show)
data Entry = Entry
  { entryContext :: Maybe Text
  , entryMsgId :: Maybe Text
  , entryPlural :: Maybe Text
  , entryStrings :: Map.Map Int Text
  , entryLine :: Int
  , entryActiveField :: Maybe POField
  }
emptyEntry :: Int -> Entry
emptyEntry line = Entry Nothing Nothing Nothing Map.empty line Nothing

-- | @parsePO file locale content@
parsePO :: FilePath -> Text -> Text -> [LocaleMessage]
parsePO file locale source = map toLocaleMessage (filter hasNonEmptyId (parseEntries (T.lines source)))
  where
    toLocaleMessage entry =
      let forms = map snd (Map.toAscList (entryStrings entry))
          singular = Map.findWithDefault "" 0 (entryStrings entry)
      in LocaleMessage
        { localeMessageKey = fromMaybe "" (entryMsgId entry)
        , localeMessageContext = entryContext entry
        , localeMessagePluralKey = entryPlural entry
        , localeMessageLocale = locale
        , localeMessageText = singular
        , localeMessagePluralForms = forms
        , localeMessagePlaceholders = extractPlaceholders (T.unlines forms)
        , localeMessageFile = file
        , localeMessageLine = Just (entryLine entry)
        }


-- | Validate gettext Plural-Forms metadata and the indexed forms in each entry.
-- The plural expression is retained as metadata; this check validates the
-- declared form count without trying to evaluate the expression.
auditPOPluralForms :: FilePath -> Text -> Text -> [LocaleIssue]
auditPOPluralForms file locale source = concatMap validateEntry pluralEntries
  where
    entries = parseEntries (T.lines source)
    header = case [T.strip (Map.findWithDefault "" 0 (entryStrings entry))
                  | entry <- entries, entryMsgId entry == Just ""] of
      (value:_) -> value
      [] -> ""
    headerValue = maybe "" T.strip (listToMaybe
      [ value
      | line <- T.lines header
      , Just value <- [T.stripPrefix "Plural-Forms:" (T.strip line)]
      ])
    headerFields = map T.strip (T.splitOn ";" headerValue)
    npluralValues =
      [ T.strip (T.drop (T.length "nplurals=") field)
      | field <- headerFields
      , T.isPrefixOf "nplurals=" field
      ]
    pluralExpressions =
      [ T.strip (T.drop (T.length "plural=") field)
      | field <- headerFields
      , T.isPrefixOf "plural=" field
      ]
    npluralValue = listToMaybe npluralValues
    pluralExpression = listToMaybe pluralExpressions
    declared = npluralValue >>= (readMaybe . T.unpack) :: Maybe Int
    pluralEntries = filter (maybe False (const True) . entryPlural) entries
    validateEntry entry =
      let present = Map.keys (entryStrings entry)
          expected = maybe [] (\count -> [0 .. count - 1]) declared
          missing = filter (\index -> Map.notMember index (entryStrings entry)) expected
          issue detail = [LocaleIssue InvalidPluralForms
            (fromMaybe "" (entryMsgId entry)) (Just locale)
            (Just file) (Just (entryLine entry)) detail]
      in if T.null headerValue || maybe True (<= 0) declared
            || length npluralValues /= 1
            || length pluralExpressions /= 1
            || maybe True T.null pluralExpression
           then issue "Plural entry cannot be validated because Plural-Forms must contain exactly one positive nplurals value and exactly one non-empty plural expression."
           else if not (null missing) || length present /= maybe 0 id declared
             then issue ("Plural-Forms declares nplurals=" <> T.pack (show (maybe 0 id declared))
               <> " but this entry has form indices " <> T.intercalate ", " (map (T.pack . show) present)
               <> "; missing indices: " <> T.intercalate ", " (map (T.pack . show) missing) <> ".")
             else []

parseEntries :: [Text] -> [Entry]
parseEntries = finish . foldl step (1, emptyEntry 1, [])
  where
    step (lineNo, current, completed) raw
      | T.null stripped =
          if hasMessage current
            then (lineNo + 1, emptyEntry (lineNo + 1), current : completed)
            else (lineNo + 1, emptyEntry (lineNo + 1), completed)
      | T.isPrefixOf "#" stripped = (lineNo + 1, current, completed)
      | Just value <- T.stripPrefix "msgctxt " stripped =
          setField lineNo MsgContextField (decodePOString value) current completed
      | Just value <- T.stripPrefix "msgid_plural " stripped =
          setField lineNo MsgIdPluralField (decodePOString value) current completed
      | Just value <- T.stripPrefix "msgid " stripped =
          let (base, done) =
                if hasMessage current
                  then (emptyEntry lineNo, current : completed)
                  else (current, completed)
          in setField lineNo MsgIdField (decodePOString value) base done
      | Just value <- T.stripPrefix "msgstr[" stripped =
          let (indexText, rest) = T.breakOn "]" value
              index = readMaybe (T.unpack indexText)
          in case (index, T.stripPrefix "]" rest) of
               (Just i, Just quoted) -> setField lineNo (MsgStrField i) (decodePOString (T.strip quoted)) current completed
               _ -> (lineNo + 1, current, completed)
      | Just value <- T.stripPrefix "msgstr " stripped =
          setField lineNo (MsgStrField 0) (decodePOString value) current completed
      | T.isPrefixOf "\"" stripped =
          let continuation = decodePOString stripped
          in (lineNo + 1, appendActive continuation current, completed)
      | otherwise = (lineNo + 1, current, completed)
      where stripped = T.strip raw
    finish (_, current, completed) =
      reverse (if hasMessage current then current : completed else completed)

setField :: Int -> POField -> Text -> Entry -> [Entry] -> (Int, Entry, [Entry])
setField lineNo field value current completed =
  (lineNo + 1, (writeField field value current) { entryLine = if field == MsgIdField then lineNo else entryLine current }, completed)

writeField :: POField -> Text -> Entry -> Entry
writeField field value entry = case field of
  MsgIdField -> entry { entryMsgId = Just value, entryActiveField = Just field }
  MsgIdPluralField -> entry { entryPlural = Just value, entryActiveField = Just field }
  MsgContextField -> entry { entryContext = Just value, entryActiveField = Just field }
  MsgStrField index ->
    entry { entryStrings = Map.insert index value (entryStrings entry), entryActiveField = Just field }

appendActive :: Text -> Entry -> Entry
appendActive value entry = case entryActiveField entry of
  Just MsgIdField -> entry { entryMsgId = Just (fromMaybe "" (entryMsgId entry) <> value) }
  Just MsgIdPluralField -> entry { entryPlural = Just (fromMaybe "" (entryPlural entry) <> value) }
  Just MsgContextField -> entry { entryContext = Just (fromMaybe "" (entryContext entry) <> value) }
  Just (MsgStrField index) ->
    entry { entryStrings = Map.insertWith (flip (<>)) index value (entryStrings entry) }
  Nothing -> entry

hasMessage :: Entry -> Bool
hasMessage = maybe False (const True) . entryMsgId

hasNonEmptyId :: Entry -> Bool
hasNonEmptyId entry = maybe False (not . T.null) (entryMsgId entry)

decodePOString :: Text -> Text
decodePOString raw =
  case eitherDecodeStrict' (TE.encodeUtf8 (T.strip raw)) of
    Right decoded -> decoded
    Left _ -> T.dropEnd 1 (T.drop 1 (T.strip raw))
