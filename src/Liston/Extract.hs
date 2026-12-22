-- | Entry point: turn one file into graph nodes, unresolved edges and messages.
module Liston.Extract (Extracted(..), extractFile, extractorVersion) where

import qualified Data.ByteString as BS
import Data.Char (toLower)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import Liston.Core.Types
import Liston.Extract.Base
import Liston.Extract.Code (extractCode)
import Liston.Extract.Data
import Liston.Parser.TreeSitter
import System.FilePath (takeExtension)

-- | Bump whenever extraction output changes; indexes built by another version
-- are rebuilt automatically.
extractorVersion :: Text
extractorVersion = "2"

extractFile :: FilePath -> FileKind -> BS.ByteString -> IO (Either Text Extracted)
extractFile path kind raw = case kind of
  JsonDataFile -> extractJson path source
  GettextPoFile -> pure (Right (extractPo path content source))
  SourceFile
    | extension `elem` [".yaml", ".yml"] -> pure (Right (extractKeyFile "yaml" path content source))
    | extension == ".toml" -> pure (Right (extractKeyFile "toml" path content source))
    | Just lang <- langForPath path -> fmap (extractCode (Env lang path source)) <$> parse lang source
    | otherwise -> pure (Left "unsupported file type")
  where
    extension = map toLower (takeExtension path)
    source = maybe raw id (BS.stripPrefix "\xEF\xBB\xBF" raw)
    content = T.filter (/= '\r') (TE.decodeUtf8With lenientDecode source)
