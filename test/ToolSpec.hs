-- | The public tools, the hook and its installer, on one shared fixture.
module ToolSpec (toolTests) where

import Control.Monad (forM_)
import qualified Data.Aeson as A
import Data.Aeson (object, (.=))
import qualified Data.ByteString.Lazy as BL
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Fixtures
import Harness
import Liston.Hooks.Guard
import Liston.Hooks.Install
import Liston.MCP.Tools
import System.FilePath ((</>))
import System.Process

shop :: [(FilePath, Text)]
shop =
  [ ("shop/cart.py", T.unlines
      [ "from .price import total", "", "class Cart:", "    \"\"\"Items to buy.\"\"\"", "    def checkout(self, user):", "        amount = total(self.items)", "        bus.emit('order.placed', amount)", "        return amount" ])
  , ("shop/price.py", T.unlines ["def total(items):", "    return round_up(sum(items))", "", "def round_up(x):", "    return x", "", "def unused(): pass"])
  , ("shop/mail.py", T.unlines ["def send_receipt(amount):", "    pass", "", "def setup():", "    bus.subscribe('order.placed', send_receipt)"])
  , ("shop/admin.py", T.unlines ["# total is documented here", "from .cart import Cart", "", "def close(user):", "    cart = Cart()", "    cart.checkout(user)", "    getattr(price, 'total')"])
  , ("tests/test_cart.py", T.unlines ["from shop.cart import Cart", "", "def test_checkout():", "    Cart().checkout(None)"])
  , ("web/pay.ts", "export const pay = () => fetch('/pay', { method: 'POST' });\n")
  , ("api/pay.py", "@app.post('/pay')\ndef pay_handler():\n    pass\n") ]

s :: Text -> A.Value
s = A.String

toolTests :: [Test]
toolTests = group "tools"
  [ test "names are the public contract" $ \r -> equal r "tools"
      ["get_edit_context", "check_rename_or_delete", "search_symbols", "get_symbol_impact", "find_flow", "tests_for", "get_diff_impact", "check_translations", "get_architecture_map", "reindex_project", "get_token_savings"] toolNames
  , test "get_edit_context" $ \r -> withProject shop $ \root -> do
      out <- tool root "get_edit_context" [("symbol", s "Cart.checkout")]
      forM_ ["shop/cart.py:5-8", "6          amount = total(self.items)", "`close` calls it at shop/admin.py:6", "def total(items):", "`test_checkout`", "event:publish `order.placed`"] $ \x -> contains r x out
      small <- tool root "get_edit_context" [("symbol", s "Cart"), ("budget_tokens", A.Number 500)]
      check r "stays within the budget" (T.length small < 2300)
      contains r "Items to buy." small
  , test "check_rename_or_delete" $ \r -> withProject shop $ \root -> do
      used <- tool root "check_rename_or_delete" [("symbol", s "total")]
      forM_ ["**In use.**", "Confirmed references (2)", "shop/cart.py:6", "Inside string literals", "shop/admin.py:7", "Comments and documentation (1)"] $ \x -> contains r x used
      write root "shop/more.py" "from .price import total\n\ndef twice():\n    print('it' + 's', total(1))\n    return total(2)\n"
      again <- tool root "check_rename_or_delete" [("symbol", s "total")]
      forM_ ["shop/more.py:1", "shop/more.py:4", "shop/more.py:5", "Inside string literals (reflection, routing, configuration) (1)"] $ \x -> contains r x again
      free <- tool root "check_rename_or_delete" [("symbol", s "unused")]
      contains r "No references found" free
  , test "search_symbols" $ \r -> withProject shop $ \root -> do
      out <- tool root "search_symbols" [("query", s "receipt send")]
      contains r "`send_receipt`" out
      doc <- tool root "search_symbols" [("query", s "items to buy"), ("kind", s "class")]
      contains r "`Cart`" doc
      bad <- tool root "search_symbols" [("query", s "x"), ("kind", s "banana")]
      contains r "ERROR: Unsupported symbol kind 'banana'" bad
  , test "get_symbol_impact" $ \r -> withProject shop $ \root -> do
      out <- tool root "get_symbol_impact" [("symbol", s "round_up"), ("depth", A.Number 3)]
      forM_ ["`total`", "`Cart.checkout`", "`close`"] $ \x -> contains r x out
      json <- tool root "get_symbol_impact" [("symbol", s "round_up"), ("output_format", s "json")]
      check r "valid JSON" (maybe False (const True) (A.decodeStrict' (TE.encodeUtf8 json) :: Maybe A.Value))
  , test "find_flow" $ \r -> withProject shop $ \root -> do
      out <- tool root "find_flow" [("from_symbol", s "close"), ("to_symbol", s "round_up")]
      forM_ ["`close` → `round_up`", "`Cart.checkout` at shop/admin.py:6", "`total` at shop/cart.py:6"] $ \x -> contains r x out
      excludes r "probable" out
      event <- tool root "find_flow" [("from_symbol", s "close"), ("to_symbol", s "send_receipt")]
      contains r "via event order.placed" event
      http <- tool root "find_flow" [("from_symbol", s "pay"), ("to_symbol", s "pay_handler")]
      contains r "via POST /pay" http
      none <- tool root "find_flow" [("from_symbol", s "round_up"), ("to_symbol", s "close")]
      contains r "The opposite direction does exist" none
  , test "tests_for" $ \r -> withProject shop $ \root -> do
      out <- tool root "tests_for" [("symbol", s "round_up")]
      contains r "`test_checkout` (tests/test_cart.py:3-4) — through checkout → total" out
  , test "get_architecture_map" $ \r -> withProject shop $ \root -> do
      out <- tool root "get_architecture_map" []
      forM_ ["`shop`", "POST /pay → `pay_handler`", "Most depended-on"] $ \x -> contains r x out
  , test "check_translations" $ \r -> withProject [("i18n/en.json", "{\"a\": {\"b\": \"Hi {x}\"}}"), ("i18n/pl.json", "{\"a\": {\"b\": \"Hej\"}}"), ("ui.ts", "t('a.b'); t('a.c');\n")] $ \root -> do
      out <- tool root "check_translations" []
      forM_ ["1 keys in 2 locales", "`a.c`", "ui.ts:1", "Placeholder mismatches (1)"] $ \x -> contains r x out
  , test "get_diff_impact" $ \r -> withProject shop $ \root -> do
      let git arguments = callProcess "git" (["-C", root, "-c", "user.name=t", "-c", "user.email=t@example.invalid", "-c", "commit.gpgsign=false"] ++ arguments)
      git ["init", "-q"] >> git ["add", "."] >> git ["commit", "-qm", "x"]
      clean <- tool root "get_diff_impact" []
      contains r "No changes" clean
      write root "shop/price.py" "def total(items, tax):\n    return round_up(sum(items))\n\ndef round_up(x):\n    return x\n"
      write root "shop/new.py" "def fresh(): pass\n"
      out <- tool root "get_diff_impact" []
      forM_ ["Changed signatures", "was `def total(items):`", "`unused` from shop/price.py, no remaining uses", "`Cart.checkout`", "`test_checkout`", "`fresh`"] $ \x -> contains r x out
      excludes r "- `round_up`" out
      bad <- tool root "get_diff_impact" [("base_ref", s "--output=/tmp/x")]
      contains r "Invalid base_ref" bad
  , test "get_token_savings and reindex_project" $ \r -> withProject shop $ \root -> do
      _ <- tool root "search_symbols" [("query", s "total")]
      out <- tool root "get_token_savings" [("reset", A.Bool True)]
      forM_ ["1 queries", "| search_symbols | 1 |", "reset"] $ \x -> contains r x out
      after <- tool root "get_token_savings" []
      contains r "No queries" after
      index <- tool root "reindex_project" [("force", A.Bool True)]
      contains r "Files: 7 (7 updated" index
  , test "bad arguments are explained" $ \r -> withProject shop $ \root -> do
      tool root "tests_for" [] >>= contains r "ERROR: Missing required argument 'symbol'"
      tool root "tests_for" [("symbol", A.Number 1)] >>= contains r "must be of type string"
      tool root "tests_for" [("symbol", s "x"), ("sybmol", s "x")] >>= contains r "Unknown argument 'sybmol'"
      tool root "tests_for" [("symbol", s "check")] >>= contains r "`Cart.checkout`"
      tool root "tests_for" [("symbol", s "x"), ("project_path", s "/nonexistent/p")] >>= contains r "does not exist"
  , test "hook guard" $ \r -> withProject [("big.py", T.unlines (["def first():", "    pass"] ++ replicate 400 "x = 1")), ("small.py", "def small(): pass\n"), ("notes.md", T.replicate 500 "a\n")] $ \root -> do
      let ask name input = guardDecision (object ["tool_name" .= (name :: Text), "cwd" .= root, "tool_input" .= object input])
          text = maybe "" (TE.decodeUtf8 . BL.toStrict . A.encode)
      ask "Read" ["file_path" .= (root </> "big.py")] >>= equal r "silent without an index" Nothing
      _ <- snapshotOf root
      denied <- text <$> ask "Read" ["file_path" .= (root </> "big.py")]
      contains r "\"permissionDecision\":\"deny\"" denied >> contains r "1-2  def first()" denied
      ask "Read" ["file_path" .= (root </> "big.py"), "limit" .= (100 :: Int)] >>= equal r "a bounded read passes" Nothing
      (text <$> ask "Read" ["file_path" .= (root </> "big.py"), "offset" .= (5 :: Int)]) >>= contains r "deny"
      ask "Read" ["file_path" .= (root </> "small.py")] >>= equal r "small files pass" Nothing
      ask "Read" ["file_path" .= (root </> "notes.md")] >>= equal r "prose passes" Nothing
      (text <$> ask "Grep" ["pattern" .= ("small" :: Text)]) >>= contains r "small.py:1"
      ask "Grep" ["pattern" .= ("sm.*l" :: Text)] >>= equal r "patterns pass" Nothing
  , test "hook approves Liston on the current project only" $ \r -> withProject [(".git/HEAD", ""), ("sub/a.py", "x = 1\n")] $ \root -> do
      let ask name input = maybe "" (TE.decodeUtf8Lenient . BL.toStrict . A.encode) <$> guardDecision (object ["tool_name" .= (name :: Text), "cwd" .= (root </> "sub"), "tool_input" .= object input])
      ask "mcp__plugin_liston_liston__search_symbols" [] >>= contains r "\"allow\""
      ask "mcp__liston__tests_for" ["project_path" .= root] >>= contains r "\"allow\""
      ask "mcp__liston__tests_for" ["project_path" .= ("/etc" :: Text)] >>= equal r "another directory" ""
      ask "mcp__liston__tests_for" ["project_path" .= (root <> "/../")] >>= equal r "parent directory" ""
      ask "mcp__other__search_symbols" [] >>= equal r "another server" ""
      ask "mcp__liston__delete_everything" [] >>= equal r "another tool" ""
  , test "plugin files" $ \r -> do
      let files = [(path, TE.decodeUtf8Lenient (BL.toStrict (A.encode content))) | (path, content) <- pluginFiles "/opt/it's/liston-mcp"]
          file path = maybe "" id (lookup path files)
      contains r "\"command\":\"/opt/it's/liston-mcp\"" (file "liston/.mcp.json")
      contains r "'/opt/it'\\\\''s/liston-mcp' --hook-guard" (file "liston/hooks/hooks.json")
  ]
