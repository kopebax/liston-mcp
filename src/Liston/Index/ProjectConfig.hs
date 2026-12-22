-- | Build manifests that decide what an import specifier means.
module Liston.Index.ProjectConfig
  ( ProjectConfig(..)
  , emptyConfig
  , isConfigFile
  , readProjectConfig
  , stripJsonComments
  ) where

import Control.Applicative ((<|>))
import qualified Data.Aeson as A
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import Data.Foldable (toList)
import Data.List (isPrefixOf, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.FilePath (joinPath, normalise, splitDirectories, takeDirectory, takeFileName, (<.>), (</>))

data ProjectConfig = ProjectConfig
  { pcTsPaths :: [(FilePath, Maybe FilePath, [(Text, [FilePath])])]
    -- ^ (directory, baseUrl, path patterns), deepest directory first
  , pcPackages :: [(Text, FilePath, [(Text, FilePath)])]
    -- ^ workspace packages: name, directory, exported subpaths
  , pcGoModules :: [(Text, FilePath)]
  , pcCrates :: [(Text, FilePath)]
  } deriving (Eq, Show)

emptyConfig :: ProjectConfig
emptyConfig = ProjectConfig [] [] [] []

isConfigFile :: FilePath -> Bool
isConfigFile path = name `elem` ["package.json", "go.mod", "Cargo.toml"]
  || (any (`isPrefixOf` name) ["tsconfig", "jsconfig"] && T.isSuffixOf ".json" (T.pack name))
  where name = takeFileName path

-- | Build the configuration from (relative path, content) pairs.
readProjectConfig :: [(FilePath, Text)] -> ProjectConfig
readProjectConfig files = ProjectConfig
  { pcTsPaths = sortOn (\(dir, _, _) -> negate (length (splitDirectories dir)))
      [ (directory path, base, patterns)
      | (path, _) <- files, takeFileName path `elem` ["tsconfig.json", "jsconfig.json"]
      , Just (base, patterns) <- [tsOptions (8 :: Int) path] ]
  , pcPackages =
      [ (name, directory path, packageExports value)
      | (path, content) <- files, takeFileName path == "package.json"
      , Just value <- [decode content], Just name <- [textAt "name" value] ]
  , pcGoModules =
      [ (T.strip name, directory path)
      | (path, content) <- files, takeFileName path == "go.mod"
      , name <- take 1 (mapMaybe (T.stripPrefix "module ") (T.lines content)) ]
  , pcCrates =
      [ (T.replace "-" "_" name, directory path </> "src")
      | (path, content) <- files, takeFileName path == "Cargo.toml", Just name <- [crateName content] ]
  }
  where
    directory path = let d = takeDirectory path in if d == "." then "" else d
    byPath = Map.fromList files
    decode = A.decodeStrict' . TE.encodeUtf8 . stripJsonComments

    -- Paths are relative to the file that declares them, also through "extends".
    tsOptions fuel path = do
      value <- Map.lookup path byPath >>= decode
      let dir = directory path
          options = at "compilerOptions" value
          base = (\b -> collapse (dir </> T.unpack b)) <$> (options >>= textAt "baseUrl")
          own = do
            table <- options >>= at "paths" >>= objectOf
            pure [ (K.toText key, [collapse (fromMaybe dir base </> T.unpack target) | target <- textsOf targets]) | (key, targets) <- KM.toList table ]
          parents = case at "extends" value of
            Just (A.String one) -> [one]
            Just (A.Array many) -> [one | A.String one <- toList many]
            _ -> []
          inherited = [ options' | fuel > 0, parent <- reverse parents, T.isPrefixOf "." parent
                      , candidate <- [collapse (dir </> T.unpack parent), collapse (dir </> T.unpack parent <.> "json")]
                      , Just options' <- [tsOptions (fuel - 1) candidate] ]
          (inheritedBase, inheritedPaths) = case inherited of
            (b, p) : _ -> (b, p)
            [] -> (Nothing, [])
      pure (base <|> inheritedBase, fromMaybe inheritedPaths own)

    crateName content =
      let package = takeWhile (not . T.isPrefixOf "[") (drop 1 (dropWhile ((/= "[package]") . T.strip) (T.lines content)))
      in case [T.dropAround (`elem` ("\" " :: String)) (T.drop 1 value) | line <- package, let (key, value) = T.breakOn "=" line, T.strip key == "name"] of
           name : _ -> Just name
           [] -> Nothing

packageExports :: A.Value -> [(Text, FilePath)]
packageExports value = fromExports ++ [(".", T.unpack entry) | entry <- catMaybes [textAt key value | key <- ["source", "module", "main", "types"]]]
  where
    fromExports = case at "exports" value of
      Just (A.String target) -> [(".", T.unpack target)]
      Just (A.Object table)
        | any (T.isPrefixOf "." . K.toText) (KM.keys table) -> [(K.toText key, T.unpack t) | (key, target) <- KM.toList table, t <- targets target]
        | otherwise -> [(".", T.unpack t) | t <- targets (A.Object table)]
      _ -> []
    targets (A.String target) = [target]
    targets (A.Object conditions) = concatMap targets (KM.elems conditions)
    targets (A.Array options) = concatMap targets (toList options)
    targets _ = []

at :: Text -> A.Value -> Maybe A.Value
at key (A.Object table) = KM.lookup (K.fromText key) table
at _ _ = Nothing

textAt :: Text -> A.Value -> Maybe Text
textAt key value = case at key value of
  Just (A.String found) -> Just found
  _ -> Nothing

objectOf :: A.Value -> Maybe A.Object
objectOf (A.Object table) = Just table
objectOf _ = Nothing

textsOf :: A.Value -> [Text]
textsOf (A.Array items) = [item | A.String item <- toList items]
textsOf _ = []

-- | Resolve @.@ and @..@ textually.
collapse :: FilePath -> FilePath
collapse = joinPath . reverse . foldl step [] . splitDirectories . normalise
  where
    step stack "." = stack
    step (top : rest) ".." | top /= ".." = rest
    step stack part = part : stack

-- | tsconfig files allow comments and trailing commas.
stripJsonComments :: Text -> Text
stripJsonComments = T.pack . commas . go . T.unpack
  where
    go ('"' : rest) = '"' : string rest
    go ('/' : '/' : rest) = go (dropWhile (/= '\n') rest)
    go ('/' : '*' : rest) = go (block rest)
    go (c : rest) = c : go rest
    go [] = []
    string ('\\' : c : rest) = '\\' : c : string rest
    string ('"' : rest) = '"' : go rest
    string (c : rest) = c : string rest
    string [] = []
    block ('*' : '/' : rest) = rest
    block (_ : rest) = block rest
    block [] = []
    commas ('"' : rest) = '"' : inString rest
    commas (',' : rest) | (c : _) <- dropWhile (`elem` (" \t\r\n" :: String)) rest, c `elem` ("]}" :: String) = commas rest
    commas (c : rest) = c : commas rest
    commas [] = []
    inString ('\\' : c : rest) = '\\' : c : inString rest
    inString ('"' : rest) = '"' : commas rest
    inString (c : rest) = c : inString rest
    inString [] = []
