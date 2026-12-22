-- | Pure helpers and data formats.
module DataSpec (dataTests) where

import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Fixtures
import Harness
import Liston.Core.Text
import Liston.Core.Types
import Liston.Data.LocaleAudit
import Liston.Data.PO
import Liston.Data.Placeholders
import Liston.Extract.Api (normalizePath)
import Liston.Extract.Data (localeForPath)
import Liston.Index.ProjectConfig (stripJsonComments)
import Liston.Index.Scanner
import Liston.Query.Diff
import Data.Maybe (mapMaybe)

dataTests :: [Test]
dataTests = group "data"
  [ test "identifier words" $ \r -> do
      equal r "camel" ["parse", "http", "request", "v2"] (identifierWords "parseHTTPRequest_v2")
      check r "word boundaries" (hasWord "id" "a.id = 1" && not (hasWord "id" "width id2") && hasWord "id" "width id")
  , test "placeholders" $ \r -> do
      equal r "printf" ["%d", "%s"] (extractPlaceholders "%s has %d, 100% of %% it")
      equal r "named" ["%(n)s", "{name}", "{{count}}"] (extractPlaceholders "{name} {{ count }} %(n)s")
      equal r "ICU" ["{n}"] (extractPlaceholders "{n, plural, one {# file} other {# files}}")
  , test "locale from path" $ \r -> do
      equal r "flat" (Just "en") (localeForPath "src/locales/en.json")
      equal r "namespaced" (Just "pt-BR") (localeForPath "public/locales/pt-BR/common.json")
      equal r "gettext" (Just "pl") (localeForPath "locale/pl/LC_MESSAGES/django.po")
      equal r "unrelated" Nothing (localeForPath "data/id.json")
  , test "PO parsing" $ \r -> do
      let messages = parsePO "pl.po" "pl" "msgid \"\"\nmsgstr \"Language: pl\\n\"\n\n# note\nmsgctxt \"menu\"\nmsgid \"Open\"\nmsgstr \"\"\n\"Otw\"\n\"órz\"\n\nmsgid \"%d file\"\nmsgid_plural \"%d files\"\nmsgstr[0] \"%d plik\"\nmsgstr[1] \"%d pliki\"\n#~ msgid \"old\"\n#~ msgstr \"stary\"\n"
      equal r "entries" [("Open", Just "menu", "Otwórz", Just 6), ("%d file", Nothing, "%d plik", Just 11)] [(localeMessageKey m, localeMessageContext m, localeMessageText m, localeMessageLine m) | m <- messages]
  , test "PO plural header" $ \r -> do
      let entry = "msgid \"a\"\nmsgid_plural \"b\"\nmsgstr[0] \"x\"\nmsgstr[1] \"y\"\n"
          header n = "msgid \"\"\nmsgstr \"Plural-Forms: nplurals=" <> n <> "; plural=(n != 1);\\n\"\n\n"
      equal r "valid" 0 (length (auditPOPluralForms "a.po" "en" (header "2" <> entry)))
      equal r "too few forms" 1 (length (auditPOPluralForms "a.po" "en" (header "3" <> entry)))
      equal r "no header" 1 (length (auditPOPluralForms "a.po" "en" entry))
  , test "locale audit" $ \r -> do
      let message key locale body = LocaleMessage key Nothing Nothing locale body [] (extractPlaceholders body) ("locales/" <> show locale) (Just 1)
          messages = [message "hi" "en" "Hi {name}", message "hi" "pl" "Hej {imie}", message "count_one" "en" "one", message "count_other" "en" "many", message "count_few" "pl" "kilka", message "gone" "en" "x", message "errors.a" "en" "A", message "errors.a" "pl" ""]
          usages = [LocaleUsage "common:hi" "a.ts" 1, LocaleUsage "count" "a.ts" 2, LocaleUsage "nope" "a.ts" 3, LocaleUsage "errors.*" "a.ts" 4]
          found = [(localeIssueKind i, localeIssueKey i) | i <- auditLocale usages messages]
      equal r "issues" [(MissingLocaleKey, "nope"), (MissingTranslation, "gone"), (PlaceholderMismatch, "hi"), (EmptyTranslation, "errors.a"), (UnusedTranslation, "gone")] found
      equal r "no catalogues, no complaints" [] (auditLocale usages [])
  , test "JSON comments" $ \r -> equal r "stripped" "{\"a\":\"//x\", \"b\":[1 ]\n }" (stripJsonComments "{\"a\":\"//x\",/* c */ \"b\":[1, ],// d\n }")
  , test "endpoint paths" $ \r -> do
      equal r "parameters" ["/users/{}", "/users/{}", "/users/{}", "/a"] (map normalizePath ["/users/:id", "users/{id}/", "https://host/users/<int:id>?q=1", "/a#b"])
  , test "ignore rules" $ \r -> do
      let ignored rules path dir = ignoredBy (mapMaybe (parseRule "") rules) path dir
      check r "any depth" (ignored ["*.log"] "a/b/x.log" False)
      check r "anchored" (ignored ["/gen"] "gen" True && not (ignored ["/gen"] "a/gen" True))
      check r "directory only" (ignored ["tmp/"] "a/tmp" True && not (ignored ["tmp/"] "a/tmp" False))
      check r "negation" (not (ignored ["*.js", "!keep.js"] "keep.js" False))
      check r "nested base" (ignoredBy (mapMaybe (parseRule "sub") ["/x.py"]) "sub/x.py" False && not (ignoredBy (mapMaybe (parseRule "sub") ["/x.py"]) "x.py" False))
  , test "diff hunks" $ \r -> equal r "parsed" (Map.fromList [("a b.py", [Hunk (1, 2) (1, 1), Hunk (9, 0) (9, 2)]), ("gone.py", [Hunk (1, 1) (0, 0)])])
      (Map.map (sortOn hunkOld) (parseHunks "diff --git a/a b.py b/a b.py\n--- a/a b.py\t\n+++ b/a b.py\t\n@@ -1,2 +1 @@ x\n--- a/fake\n-old\n+new\n@@ -9,0 +9,2 @@\n+++ b/fake\n+y\ndiff --git a/gone.py b/gone.py\n--- a/gone.py\n+++ /dev/null\n@@ -1 +0,0 @@\n-z\n"))
  , expectations "JSON, YAML and TOML keys"
      [ ("conf/app.json", "{\n  \"db\": {\n    \"host\": \"x\",\n    \"pools\": [{\"size\": 1}, {\"size\": 2}]\n  }\n}\n")
      , ("conf/app.yaml", "# c\nserver:\n  port: 1\n  names:\n    - id: a\n      tag: b\n  text: |\n    not: a key\nother: 2\n")
      , ("conf/app.toml", "top = 1\n[tool.x]\nname = \"a = b\"\n[[item]]\nid = 1\n") ]
      [ Has "conf/app.json::db.pools.size" DataKeySymbol, Span "conf/app.json::db.host" 3 3
      , Has "conf/app.yaml::server.names.id" DataKeySymbol, Has "conf/app.yaml::server.names.tag" DataKeySymbol, Has "conf/app.yaml::other" DataKeySymbol, HasNot "conf/app.yaml::server.text.not", HasNot "conf/app.yaml::server.other"
      , Has "conf/app.toml::tool.x.name" DataKeySymbol, Has "conf/app.toml::item.id" DataKeySymbol, Has "conf/app.toml::top" DataKeySymbol ]
  ]
