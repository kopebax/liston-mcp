{-# LANGUAGE CApiFFI #-}

-- | Tree-sitter binding: parses bytes into an immutable, language-neutral tree.
-- Everything language-specific lives in "Liston.Extract".
module Liston.Parser.TreeSitter
  ( Lang(..)
  , langName
  , langFamily
  , langForPath
  , sourceExtensions
  , Node(..)
  , parse
  , parseJson
  , nodeText
  , field
  , fields
  , childOf
  , childrenOf
  , namedKids
  , descendants
  ) where

import Control.Exception (bracket)
import Data.Array (Array, bounds, inRange, listArray, (!))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Unsafe as BU
import Data.Char (toLower)
import Data.Int (Int32)
import Data.List (find)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import Data.Word (Word16, Word32)
import Foreign (Ptr, Storable(..), alloca, nullPtr, plusPtr)
import Foreign.C.String (CString, peekCString)
import System.FilePath (takeExtension, takeFileName)
import System.IO.Unsafe (unsafePerformIO)

data Lang
  = JavaScript | TypeScript | TSX | Python | Go | Rust | Java | CSharp | PHP
  | Bash | PowerShell | SQL | Haskell | Perl
  deriving (Eq, Ord, Show, Enum, Bounded)

langName :: Lang -> Text
langName = \case
  JavaScript -> "javascript"
  TypeScript -> "typescript"
  TSX -> "typescript"
  Python -> "python"
  Go -> "go"
  Rust -> "rust"
  Java -> "java"
  CSharp -> "csharp"
  PHP -> "php"
  Bash -> "bash"
  PowerShell -> "powershell"
  SQL -> "sql"
  Haskell -> "haskell"
  Perl -> "perl"

-- | Languages that can call each other directly share a family.
langFamily :: Text -> Text
langFamily "typescript" = "javascript"
langFamily other = other

extensionTable :: [(String, Lang)]
extensionTable =
  [ (".js", JavaScript), (".mjs", JavaScript), (".cjs", JavaScript), (".jsx", JavaScript)
  , (".ts", TypeScript), (".mts", TypeScript), (".cts", TypeScript), (".tsx", TSX)
  , (".py", Python), (".pyi", Python), (".go", Go), (".rs", Rust), (".java", Java), (".cs", CSharp)
  , (".php", PHP), (".sh", Bash), (".bash", Bash), (".bats", Bash)
  , (".ps1", PowerShell), (".psm1", PowerShell), (".sql", SQL), (".hs", Haskell)
  , (".pl", Perl), (".pm", Perl), (".t", Perl)
  ]

sourceExtensions :: [String]
sourceExtensions = map fst extensionTable

langForPath :: FilePath -> Maybe Lang
langForPath path
  -- takeExtension ".bashrc" is ".bashrc", so dotfiles need a name check.
  | takeFileName path `elem` [".bashrc", ".bash_profile", ".bash_aliases", ".profile"] = Just Bash
  | otherwise = lookup (map toLower (takeExtension path)) extensionTable

data Node = Node
  { nType   :: !Text
  , nField  :: !Text  -- ^ field name inside the parent, or empty
  , nStart  :: !Int   -- ^ byte offset
  , nEnd    :: !Int
  , nRow    :: !Int   -- ^ 1-based first line
  , nEndRow :: !Int   -- ^ 1-based last line that holds text
  , nNamed  :: !Bool
  , nKids   :: [Node]
  } deriving (Eq, Show)

nodeText :: BS.ByteString -> Node -> Text
nodeText source node =
  TE.decodeUtf8With lenientDecode (BS.take (nEnd node - nStart node) (BS.drop (nStart node) source))

field :: Text -> Node -> Maybe Node
field name = find ((== name) . nField) . nKids

fields :: Text -> Node -> [Node]
fields name = filter ((== name) . nField) . nKids

childOf :: [Text] -> Node -> Maybe Node
childOf types = find ((`elem` types) . nType) . nKids

childrenOf :: [Text] -> Node -> [Node]
childrenOf types = filter ((`elem` types) . nType) . nKids

namedKids :: Node -> [Node]
namedKids = filter nNamed . nKids

-- | The node itself followed by everything below it.
descendants :: Node -> [Node]
descendants node = node : concatMap descendants (nKids node)

-- FFI ------------------------------------------------------------------------

data Language

data RawNode = RawNode !Word32 !Word32 !Word32 !Word32 !Word32 !Word16 !Word16 !Word32

instance Storable RawNode where
  sizeOf _ = 28
  alignment _ = 4
  peek p = RawNode <$> peekByteOff p 0 <*> peekByteOff p 4 <*> peekByteOff p 8 <*> peekByteOff p 12
    <*> peekByteOff p 16 <*> peekByteOff p 20 <*> peekByteOff p 22 <*> peekByteOff p 24
  poke _ _ = error "RawNode is read-only"

foreign import ccall safe "liston_parse"
  c_parse :: Ptr Language -> CString -> Word32 -> Ptr (Ptr RawNode) -> Ptr Word32 -> IO Int32
foreign import ccall unsafe "liston_free" c_free :: Ptr RawNode -> IO ()
foreign import ccall unsafe "liston_symbol_name" c_symbolName :: Ptr Language -> Word16 -> IO CString
foreign import ccall unsafe "liston_symbol_count" c_symbolCount :: Ptr Language -> IO Word32
foreign import ccall unsafe "liston_field_name" c_fieldName :: Ptr Language -> Word16 -> IO CString
foreign import ccall unsafe "liston_field_count" c_fieldCount :: Ptr Language -> IO Word32

foreign import ccall unsafe tree_sitter_javascript :: Ptr Language
foreign import ccall unsafe tree_sitter_typescript :: Ptr Language
foreign import ccall unsafe tree_sitter_tsx :: Ptr Language
foreign import ccall unsafe tree_sitter_python :: Ptr Language
foreign import ccall unsafe tree_sitter_go :: Ptr Language
foreign import ccall unsafe tree_sitter_rust :: Ptr Language
foreign import ccall unsafe tree_sitter_java :: Ptr Language
foreign import ccall unsafe tree_sitter_c_sharp :: Ptr Language
foreign import ccall unsafe tree_sitter_php :: Ptr Language
foreign import ccall unsafe tree_sitter_bash :: Ptr Language
foreign import ccall unsafe tree_sitter_powershell :: Ptr Language
foreign import ccall unsafe tree_sitter_sql :: Ptr Language
foreign import ccall unsafe tree_sitter_haskell :: Ptr Language
foreign import ccall unsafe tree_sitter_perl :: Ptr Language
foreign import ccall unsafe tree_sitter_json :: Ptr Language

data Grammar = Grammar (Ptr Language) (Array Word16 Text) (Array Word16 Text)

loadGrammar :: Ptr Language -> Grammar
loadGrammar language = unsafePerformIO $ do
  symbols <- c_symbolCount language
  fieldCount <- c_fieldCount language
  symbolNames <- mapM (\i -> c_symbolName language i >>= readName) [0 .. fromIntegral symbols - 1]
  fieldNames <- mapM (\i -> c_fieldName language i >>= readName) [1 .. fromIntegral fieldCount]
  pure (Grammar language
    (listArray (0, fromIntegral symbols - 1) symbolNames)
    (listArray (0, fromIntegral fieldCount) ("" : fieldNames)))
  where readName pointer = T.pack <$> peekCString pointer
{-# NOINLINE loadGrammar #-}

grammars :: Array Int Grammar
grammars = listArray (0, fromEnum (maxBound :: Lang)) (map (loadGrammar . pointer) [minBound ..])
  where
    pointer = \case
      JavaScript -> tree_sitter_javascript
      TypeScript -> tree_sitter_typescript
      TSX -> tree_sitter_tsx
      Python -> tree_sitter_python
      Go -> tree_sitter_go
      Rust -> tree_sitter_rust
      Java -> tree_sitter_java
      CSharp -> tree_sitter_c_sharp
      PHP -> tree_sitter_php
      Bash -> tree_sitter_bash
      PowerShell -> tree_sitter_powershell
      SQL -> tree_sitter_sql
      Haskell -> tree_sitter_haskell
      Perl -> tree_sitter_perl
{-# NOINLINE grammars #-}

jsonGrammar :: Grammar
jsonGrammar = loadGrammar tree_sitter_json
{-# NOINLINE jsonGrammar #-}

-- | Parse source text. Tree-sitter recovers from syntax errors, so 'Left' means
-- the grammar could not be loaded or the time budget ran out.
parse :: Lang -> BS.ByteString -> IO (Either Text Node)
parse lang = parseWith (grammars ! fromEnum lang)

parseJson :: BS.ByteString -> IO (Either Text Node)
parseJson = parseWith jsonGrammar

parseWith :: Grammar -> BS.ByteString -> IO (Either Text Node)
parseWith (Grammar language symbolNames fieldNames) source =
  BU.unsafeUseAsCStringLen source $ \(text, len) ->
    alloca $ \nodesOut -> alloca $ \countOut -> do
      status <- c_parse language text (fromIntegral len) nodesOut countOut
      case status of
        0 -> bracket (peek nodesOut) c_free $ \nodes -> do
          count <- peek countOut
          if count == 0 || nodes == nullPtr
            then pure (Left "empty syntax tree")
            else Right <$> build nodes 0
        1 -> pure (Left "grammar is incompatible with the Tree-sitter runtime")
        2 -> pure (Left "parsing exceeded its time budget")
        _ -> pure (Left "out of memory while parsing")
  where
    build :: Ptr RawNode -> Int -> IO Node
    build nodes index = do
      RawNode startByte endByte startRow endRow below symbol fieldId named <-
        peek (nodes `plusPtr` (index * 28))
      kids <- buildKids nodes (index + 1) (index + fromIntegral below)
      -- A node that ends at column zero does not occupy its last row.
      let endsOnNewline = endByte > startByte && BS.index source (fromIntegral endByte - 1) == 10
          lastRow = if endsOnNewline && endRow > startRow then endRow - 1 else endRow
      pure $! Node
        { nType = lookupName symbolNames symbol
        , nField = lookupName fieldNames fieldId
        , nStart = fromIntegral startByte
        , nEnd = fromIntegral endByte
        , nRow = fromIntegral startRow + 1
        , nEndRow = fromIntegral lastRow + 1
        , nNamed = named /= 0
        , nKids = kids
        }
    buildKids nodes index end
      | index > end = pure []
      | otherwise = do
          RawNode _ _ _ _ below _ _ _ <- peek (nodes `plusPtr` (index * 28))
          kid <- build nodes index
          (kid :) <$> buildKids nodes (index + 1 + fromIntegral below) end
    -- Symbol 65535 is Tree-sitter's ERROR node and is outside the name table.
    lookupName names key = if inRange (bounds names) key then names ! key else "ERROR"
