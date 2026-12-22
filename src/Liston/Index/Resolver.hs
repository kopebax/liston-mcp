-- | Links references to declarations once the whole project is known.
--
-- Resolution is a pure function of the extracted graph and the build
-- manifests, so an incremental update gives exactly the same edges as a full
-- rebuild. A reference is linked only on evidence; when several declarations
-- fit equally well it stays unresolved.
module Liston.Index.Resolver (resolveEdges, importedFiles) where

import Control.Applicative ((<|>))
import Control.Exception (evaluate)
import Data.Char (isUpper)
import qualified Data.HashMap.Lazy as LazyHM
import qualified Data.HashMap.Strict as HM
import qualified Data.HashSet as HS
import Data.List (isPrefixOf, isSuffixOf, nub, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Liston.Core.Parallel (parallelMap)
import Liston.Core.Types
import Liston.Index.ProjectConfig
import Liston.Parser.TreeSitter (langFamily)
import System.FilePath (dropExtension, joinPath, normalise, splitDirectories, takeDirectory, takeExtension, takeFileName, (</>))

type Family = Text

data Binding
  = Bound [FilePath] Text      -- ^ one name exported by these files
  | Namespace [FilePath]       -- ^ a module object
  | External                   -- ^ outside the project

data World = World
  { wByName :: HM.HashMap (Family, Text) [GraphNode]
  , wInFile :: HM.HashMap (FilePath, Text) [GraphNode]
  , wLoneType, wLoneCallable, wLoneMethod :: LazyHM.HashMap (Family, Text) Found
    -- ^ names with a single declaration of that sort in the language
  , wByQual :: HM.HashMap (Family, Text) [GraphNode]
  , wById :: HM.HashMap Text GraphNode
  , wFiles :: Set.Set FilePath
  , wDirs :: HM.HashMap FilePath [FilePath]
  , wPackages :: HM.HashMap (Family, Text) [FilePath]
  , wPackageOf :: HM.HashMap FilePath Text
  , wExports :: HM.HashMap FilePath Text                 -- ^ default export name
  , wBindings :: HM.HashMap FilePath (HM.HashMap Text Binding)
  , wStars :: HM.HashMap FilePath [[FilePath]]           -- ^ wildcard imports inside the project
  , wHasImports :: HS.HashSet FilePath
  , wFieldTypes :: HM.HashMap Text Text
  , wSupers :: HM.HashMap Text [Text]
  , wWire :: HM.HashMap Text [Text]
  }

-- | Link every edge that has evidence, on several threads. The result has the
-- order of the input.
resolveEdges :: Int -> ProjectConfig -> [GraphNode] -> [GraphEdge] -> IO [GraphEdge]
resolveEdges workers config nodes edges = concat <$> parallelMap workers resolveChunk (chunks edges)
  where
    chunks list = case splitAt 2000 list of
      ([], _) -> []
      (chunk, rest) -> chunk : chunks rest
    resolveChunk chunk = let done = map resolve chunk in done <$ mapM_ evaluate done
    world = buildWorld config nodes edges
    resolve edge
      | edgeKind edge == Contains || (edgeKind edge == DefinesDataKey && edgeReceiver edge /= Just "wire") = edge
      | otherwise = case resolveEdge config world edge of
          Just (target, confidence) | target /= edgeSourceId edge || edgeKind edge == Calls ->
            edge { edgeTargetId = Just target, edgeConfidence = confidence }
          _ -> edge { edgeTargetId = Nothing, edgeConfidence = Heuristic }

-- | Files that an import edge can refer to.
importedFiles :: ProjectConfig -> [GraphNode] -> [GraphEdge] -> GraphEdge -> [FilePath]
importedFiles config nodes edges = \edge -> resolveImport config world (edgeFilePath edge) (edgeTargetName edge)
  where world = buildWorld config nodes edges

buildWorld :: ProjectConfig -> [GraphNode] -> [GraphEdge] -> World
buildWorld config nodes edges = world
  where
    code = [n | n <- nodes, nodeKind n `notElem` [DataKeySymbol, FileSymbol]]
    family = langFamily . nodeLanguage
    multi pairs = HM.fromListWith (flip (++)) [(key, [value]) | (key, value) <- pairs]
    files = Set.fromList (map nodeFilePath nodes)
    packageNames = HM.fromList
      [ (nodeFilePath n, name)
      | n <- code, nodeKind n == ModuleSymbol, nodeId n == T.pack (nodeFilePath n) <> "::module"
      , Just name <- [T.stripPrefix "package " (nodeSignature n) <|> T.stripPrefix "namespace " (nodeSignature n) <|> haskellModule n] ]
    haskellModule n = if nodeLanguage n == "haskell" then T.stripPrefix "module " (nodeSignature n) else Nothing
    imports = [e | e <- edges, edgeKind e == Imports]
    -- The knot is tied lazily: imports only need files and packages, supertypes
    -- only need imports.
    world = World
      { wByName = multi [((family n, nodeName n), n) | n <- code, not (isModule n)]
      , wInFile = multi [((nodeFilePath n, nodeName n), n) | n <- code, not (isModule n)]
      , wLoneType = lone isTypeNode
      , wLoneCallable = lone (\n -> isCallableOrType n && (nodeKind n /= MethodSymbol || haskellGlobal n))
      , wLoneMethod = lone ((== MethodSymbol) . nodeKind)
      , wByQual = multi [((family n, nodeQualifiedName n), n) | n <- code, not (isModule n)]
      , wById = HM.fromList [(nodeId n, n) | n <- nodes]
      , wFiles = files
      , wDirs = multi [(directoryOf path, path) | path <- Set.toList files]
      , wPackages = HM.map nub (multi [((family n, name), nodeFilePath n) | n <- code, isModule n, Just name <- [HM.lookup (nodeFilePath n) packageNames]])
      , wPackageOf = packageNames
      , wExports = HM.fromList [(edgeFilePath e, edgeTargetName e) | e <- edges, edgeReceiver e == Just "export:default"]
      , wBindings = HM.fromListWith HM.union
          [ (edgeFilePath e, HM.singleton local (binding e original))
          | e <- imports, Just receiver <- [edgeReceiver e], receiver /= "*"
          , let (local, rest) = T.breakOn "|" receiver, let original = T.drop 1 rest ]
      , wStars = multi [(edgeFilePath e, found) | e <- imports, edgeReceiver e == Just "*", let found = imported e, not (null found)]
      , wHasImports = HS.fromList (map edgeFilePath imports)
      , wFieldTypes = HM.fromListWith (\_ first -> first) [(edgeSourceId e, edgeTargetName e) | e <- edges, edgeReceiver e == Just "type:field"]
      , wSupers = HM.fromListWith (flip (++))
          [ (edgeSourceId e, [nodeId target])
          | e <- edges, edgeKind e `elem` [Inherits, Implements]
          , Just (target, _) <- [lookupType world (edgeFilePath e) (sourceScope e) (edgeTargetName e)], nodeId target /= edgeSourceId e ]
      , wWire = HM.map nub (multi [(edgeTargetName e, edgeSourceId e) | e <- edges, edgeKind e == DefinesDataKey, edgeReceiver e == Just "wire"])
      }
    -- A stub or fake in the tests does not make the real declaration ambiguous.
    single found = only NameOnly found <|> only NameOnly (filter (not . isTestPath . nodeFilePath) found)
    lone wanted = LazyHM.mapMaybe single (multi [((family n, nodeName n), n) | n <- code, not (isModule n), wanted n])
    sourceScope e = maybe "" nodeQualifiedName (HM.lookup (edgeSourceId e) (wById world))
    isModule n = nodeKind n `elem` [ModuleSymbol, FileSymbol] && T.isSuffixOf "::module" (nodeId n)
    imported e = resolveImport config world (edgeFilePath e) (edgeTargetName e)
    binding e original
      | original == "*" = if null found then External else Namespace found
      | not (null nested) = Namespace nested
      | null found = External
      | otherwise = Bound found original
      where
        found = imported e
        -- "from pkg import module" and "use crate::a::b" may name a module.
        nested = case takeExtension (edgeFilePath e) of
          ext | ext `elem` [".py", ".pyi"], null (declaredIn found) -> resolveImport config world (edgeFilePath e) (joinDots (edgeTargetName e) original)
              | ext == ".rs", null (declaredIn found) -> resolveImport config world (edgeFilePath e) (edgeTargetName e <> "::" <> original)
              | ext == ".php" -> packageFiles "php" (edgeTargetName e <> "\\" <> original)
          _ -> []
        declaredIn paths = concat [HM.findWithDefault [] (p, original) (wInFile world) | p <- paths]
    joinDots spec name = if T.isSuffixOf "." spec then spec <> name else spec <> "." <> name
    packageFiles fam name = HM.findWithDefault [] (fam, name) (wPackages world)

familyOfPath :: World -> FilePath -> Family
familyOfPath world path = maybe "" (langFamily . nodeLanguage) (HM.lookup (T.pack path <> "::module") (wById world))

directoryOf :: FilePath -> FilePath
directoryOf path = let d = takeDirectory path in if d == "." then "" else d

-- Imports --------------------------------------------------------------------

resolveImport :: ProjectConfig -> World -> FilePath -> Text -> [FilePath]
resolveImport config world from spec = case familyOfPath world from of
  "javascript" -> take 1 (javascript spec)
  "python" -> take 1 python
  "go" -> case [ inDir (dir </> T.unpack (T.dropWhile (== '/') rest)) | (name, dir) <- pcGoModules config, Just rest <- [T.stripPrefix name spec], T.null rest || T.isPrefixOf "/" rest ] of
    found : _ -> filter ((== ".go") . takeExtension) found
    [] -> []
  "rust" -> take 1 rust
  "java" -> package "java" spec `orElse` typeFile "java" "."
  "csharp" -> package "csharp" spec
  "php" -> package "php" spec
  "haskell" -> package "haskell" spec
  "perl" | T.isInfixOf "." spec -> script
         | otherwise -> case [nodeFilePath n | n <- HM.findWithDefault [] ("perl", spec) (wByQual world), nodeKind n == PackageSymbol] of
             [] -> suffixMatch (T.unpack (T.replace "::" "/" spec) ++ ".pm")
             found -> nub found
  "bash" -> script
  "powershell" -> script
  _ -> []
  where
    exists = (`Set.member` wFiles world)
    inDir dir = HM.findWithDefault [] (tidyPath dir) (wDirs world)
    package fam name = HM.findWithDefault [] (fam, name) (wPackages world)
    orElse [] other = other
    orElse found _ = found
    fromDir = directoryOf from
    -- "import static a.X.method": the specifier names a type, not a package.
    typeFile fam separator =
      let (prefix, leaf) = T.breakOnEnd separator spec
      in [nodeFilePath n | n <- HM.findWithDefault [] (fam, leaf) (wByName world), nodeFilePath n `elem` package fam (T.dropEnd 1 prefix)]

    javascript name
      | T.isPrefixOf "." name = jsFile (fromDir </> T.unpack name)
      | otherwise = take 1 (concatMap mapped configs) ++ concatMap workspace (pcPackages config)
      where
        configs = [c | c@(dir, _, _) <- pcTsPaths config, within dir from]
        mapped (_, base, patterns) =
          concat [ concatMap (jsFile . fill star) targets | (pattern, targets) <- sortOn (negate . T.length . fst) patterns, Just star <- [matchStar pattern name] ]
            ++ maybe [] (\b -> jsFile (b </> T.unpack name)) base
        workspace (packageName, dir, exports)
          | name == packageName = concat [jsFile (dir </> target) | (".", target) <- exports] ++ jsFile dir ++ jsFile (dir </> "src")
          | Just sub <- T.stripPrefix (packageName <> "/") name =
              concat [jsFile (dir </> fill star target) | (key, target) <- exports, Just star <- [matchStar key ("./" <> sub)]]
                ++ jsFile (dir </> T.unpack sub) ++ jsFile (dir </> "src" </> T.unpack sub)
          | otherwise = []
    fill star = T.unpack . T.replace "*" star . T.pack
    matchStar pattern name = case T.breakOn "*" pattern of
      (whole, "") -> if whole == name then Just "" else Nothing
      (before, after) -> T.stripPrefix before name >>= T.stripSuffix (T.drop 1 after)
    jsFile raw =
      let path = tidyPath raw
          stem = if takeExtension path `elem` [".js", ".mjs", ".cjs", ".jsx"] then dropExtension path else path
          -- Build output is not indexed; its source usually is.
          sources = [joinPath ("src" : drop 1 parts) | let parts = splitDirectories stem, take 1 parts == ["dist"]]
                 ++ [joinPath (before ++ "src" : drop 1 after) | let (before, after) = break (== "dist") (splitDirectories stem), not (null after)]
          try s = [s ++ ext | ext <- extensions] ++ [s </> ("index" ++ ext) | ext <- extensions]
          extensions = [".ts", ".tsx", ".d.ts", ".js", ".jsx", ".mts", ".cts", ".mjs", ".cjs"]
      in take 1 (filter exists (path : concatMap try (stem : path : sources)))

    python =
      let (dots, name) = T.span (== '.') spec
          relative = T.unpack (T.replace "." "/" name)
          levels = T.length dots
          ups = iterate directoryOf fromDir
          at dir = [ p | p <- [tidyPath (dir </> relative) ++ ".py" | not (null relative)] ++ [tidyPath (dir </> relative </> "__init__.py"), tidyPath (dir </> relative) ++ ".pyi"], exists p ]
      in if levels > 0 then at (ups !! (levels - 1))
         -- Absolute imports are searched from the closest enclosing root.
         else listOr (concatMap at (takeUntilRoot ups ++ ["src", "lib"])) (if T.isInfixOf "." name then suffixMatch (relative ++ ".py") else [])
    listOr found other = if null found then other else found
    takeUntilRoot ups = let (before, rest) = span (not . null) ups in before ++ take 1 rest

    rust = case T.splitOn "::" spec of
      "crate" : rest -> maybe [] (`moduleAt` rest) crateRoot
      "self" : rest -> moduleAt selfDir rest
      parts@("super" : _) -> let (supers, rest) = span (== "super") parts in moduleAt (iterate directoryOf selfDir !! length supers) rest
      first : rest
        | Just name <- T.stripPrefix "mod:" first -> moduleAt selfDir (name : rest)
        | Just dir <- lookup first (pcCrates config) -> moduleAt (tidyPath dir) rest
        | otherwise -> moduleAt selfDir (first : rest) ++ maybe [] (`moduleAt` (first : rest)) crateRoot
      [] -> []
    selfDir | takeFileName from `elem` ["mod.rs", "lib.rs", "main.rs"] = fromDir
            | otherwise = dropExtension from
    crateRoot = listToMaybe [dir | dir <- takeUntilRoot (iterate directoryOf fromDir), any (exists . tidyPath . (dir </>)) ["lib.rs", "main.rs"]]
    moduleAt dir [] = filter exists (map (tidyPath . (dir </>)) ["lib.rs", "main.rs", "mod.rs"] ++ [dir ++ ".rs"])
    moduleAt dir parts = let base = tidyPath (dir </> joinPath (map T.unpack parts)) in filter exists [base ++ ".rs", base </> "mod.rs"]

    -- Shell paths often start with a computed directory: "$DIR/lib.sh".
    script =
      let parts = splitDirectories (T.unpack (T.replace "\\" "/" spec))
          static = dropWhile (\p -> any (`elem` ("$(){}\"" :: String)) p) parts
          path = joinPath static
          computed = length static /= length parts
      in if null static then [] else
         listOr (take 1 (filter exists [tidyPath (fromDir </> path), tidyPath path])) (if computed || not ("." `isPrefixOf` path) then suffixMatch path else [])

    suffixMatch path = case [f | f <- Set.toList (wFiles world), f == path || ('/' : path) `isSuffixOf` f] of
      [single] -> [single]
      _ -> []

within :: FilePath -> FilePath -> Bool
within dir path = null dir || (dir ++ "/") `isPrefixOf` path

tidyPath :: FilePath -> FilePath
tidyPath = joinPath . reverse . foldl step [] . splitDirectories . normalise
  where
    step stack "." = stack
    step (top : rest) ".." | top /= ".." = rest
    step stack part = part : stack

-- Names ----------------------------------------------------------------------

type Found = (GraphNode, Confidence)

only :: Confidence -> [GraphNode] -> Maybe Found
only confidence found = case dedupe found of
  [node] -> Just (node, confidence)
  many@(node : rest)
    -- Overloads of one declaration are one symbol for navigation.
    | all (\n -> nodeQualifiedName n == nodeQualifiedName node && nodeFilePath n == nodeFilePath node) rest -> Just (node, confidence)
    | [callable] <- filter isCallableOrType many -> Just (callable, confidence)
  _ -> Nothing
  where dedupe = Map.elems . Map.fromList . map (\n -> (nodeId n, n))

isCallableOrType, isTypeNode :: GraphNode -> Bool
isCallableOrType node = nodeKind node `elem` [FunctionSymbol, MethodSymbol, ProcedureSymbol] || isTypeNode node
isTypeNode node = nodeKind node `elem` [ClassSymbol, InterfaceSymbol, StructSymbol, EnumSymbol, TraitSymbol, TypeSymbol, PackageSymbol]

-- | Declarations visible as @name@ in these files, following re-exports level
-- by level and visiting every file once.
exported :: World -> [FilePath] -> Text -> [GraphNode]
exported world files name = go (8 :: Int) Set.empty [(file, name) | file <- files]
  where
    go fuel seen frontier
      | fuel == 0 || null frontier = []
      | not (null direct) = nubNodes direct
      -- "import static a.Util.clean" names a member.
      | not (null staticMembers) = staticMembers
      | otherwise = go (fuel - 1) seen' (filter (`Set.notMember` seen') (nub (concatMap reexported frontier)))
      where
        seen' = Set.union seen (Set.fromList frontier)
        direct = [n | at <- frontier, n <- candidates at, topLevel n]
        staticMembers = [n | at@(path, _) <- frontier, familyOfPath world path == "java", n <- candidates at, nodeKind n `elem` [MethodSymbol, FieldSymbol, ConstantSymbol]]
    wantedName path wanted = if wanted == "default" then HM.lookup path (wExports world) else Just wanted
    candidates (path, wanted) =
      concat [HM.findWithDefault [] (path, w) (wInFile world) | Just w <- [wantedName path wanted]]
    topLevel n = nodeQualifiedName n == nodeName n || (nodeLanguage n `elem` ["perl", "csharp", "rust"] && nodeKind n /= FieldSymbol) || haskellGlobal n
    reexported (path, wanted)
      | fam `elem` ["java", "csharp", "go", "php"] = []
      | otherwise =
          [ (target, original)
          | Just w <- [wantedName path wanted]
          , Just (Bound targets original) <- [HM.lookup path (wBindings world) >>= HM.lookup w], target <- targets ]
          -- Following every wildcard only pays off for names the project has.
          ++ [ (target, wanted) | wanted /= "default", HM.member (fam, wanted) (wByName world) || fam == "javascript", targets <- HM.findWithDefault [] path (wStars world), target <- targets ]
      where fam = familyOfPath world path

-- | Constructors, record fields and class methods are top-level names in
-- Haskell; methods of an instance are not separate names.
haskellGlobal :: GraphNode -> Bool
haskellGlobal n = nodeLanguage n == "haskell" && not (T.any (== ' ') (nodeQualifiedName n))

nubNodes :: [GraphNode] -> [GraphNode]
nubNodes = Map.elems . Map.fromList . map (\n -> (nodeId n, n))

-- | Lexical scope, then the file, its imports and its package.
-- 'Left' means the name is known to come from outside the project.
lookupName :: World -> FilePath -> Text -> (GraphNode -> Bool) -> Text -> Either () (Maybe Found)
lookupName world path scope wanted name
  | Just found <- only Exact lexical = Right (Just found)
  | Just binding <- HM.lookup path (wBindings world) >>= HM.lookup name = case binding of
      External -> Left ()
      Namespace files -> Right (only Exact (filter wanted (exported world files name)) <|> only Exact (filter wanted (exported world files "default")) <|> moduleNode files)
      Bound files original -> Right (only Exact (filter wanted (exported world files original)))
  | Just found <- only Exact starred = Right (Just found)
  | Just found <- only Scoped packaged = Right (Just found)
  | otherwise = Right Nothing
  where
    fam = familyOfPath world path
    same = filter wanted (HM.findWithDefault [] (path, name) (wInFile world))
    lexical = firstNonEmpty ([[n | n <- same, nodeQualifiedName n == prefix <> separator <> name] | prefix <- scopes] ++ [[n | n <- same, nodeQualifiedName n == name || haskellGlobal n]])
    separator = if fam == "perl" then "::" else "."
    scopes = enclosing separator scope
    starred = nubNodes (concat [filter wanted (exported world files name) | files <- HM.findWithDefault [] path (wStars world)])
    packaged = if not (HM.member (fam, name) (wByName world)) then [] else case (fam, HM.lookup path (wPackageOf world)) of
      ("go", _) -> [n | file <- HM.findWithDefault [] (directoryOf path) (wDirs world), n <- inFile file]
      (_, Just package) | fam `elem` ["java", "csharp", "php"] -> [n | file <- HM.findWithDefault [] (fam, package) (wPackages world), n <- inFile file]
      _ -> []
    inFile file = [n | n <- HM.findWithDefault [] (file, name) (wInFile world), nodeQualifiedName n == name, wanted n]
    moduleNode files = case files of
      [file] -> (\n -> (n, Exact)) <$> HM.lookup (T.pack file <> "::module") (wById world)
      _ -> Nothing

firstNonEmpty :: [[a]] -> [a]
firstNonEmpty = fromMaybe [] . listToMaybe . filter (not . null)

-- | @a.b.c@ → @[a.b.c, a.b, a]@
enclosing :: Text -> Text -> [Text]
enclosing separator scope
  | T.null scope = []
  | otherwise = scope : case T.breakOnEnd separator scope of
      ("", _) -> []
      (prefix, _) -> enclosing separator (T.dropEnd (T.length separator) prefix)

lookupType :: World -> FilePath -> Text -> Text -> Maybe Found
lookupType world path scope dotted
  | (prefix, name) <- T.breakOnEnd "." dotted, not (T.null prefix) =
      case HM.lookup path (wBindings world) >>= HM.lookup (T.dropEnd 1 prefix) of
        Just (Namespace files) -> only Exact (filter isTypeNode (exported world files name))
        Just External -> Nothing
        _ -> lookupType world path scope name
lookupType world path scope name = case lookupName world path scope isTypeNode name of
  Left () -> Nothing
  Right (Just found) -> Just found
  Right Nothing -> unique world path (wLoneType world) name

-- | The only declaration with this name in the language. This is a guess, and
-- languages with explicit imports would not see it at all.
unique :: World -> FilePath -> LazyHM.HashMap (Family, Text) Found -> Text -> Maybe Found
unique world path declared name
  | fam `elem` ["python", "go"] = Nothing
  | fam == "javascript" && HS.member path (wHasImports world) = Nothing
  | otherwise = LazyHM.lookup (fam, name) declared
  where fam = familyOfPath world path

-- | A member of a type or of its supertypes, nearest first.
member :: World -> GraphNode -> Text -> Maybe GraphNode
member world start name = go Set.empty [start]
  where
    go _ [] = Nothing
    go seen (owner : rest)
      | Set.member (nodeId owner) seen = go seen rest
      | otherwise = own owner <|> go (Set.insert (nodeId owner) seen) (rest ++ supers owner)
    supers owner = mapMaybe (`HM.lookup` wById world) (HM.findWithDefault [] (nodeId owner) (wSupers world))
    own owner =
      let fam = langFamily (nodeLanguage owner)
          separator = if fam == "perl" then "::" else "."
          found = HM.findWithDefault [] (fam, nodeQualifiedName owner <> separator <> name) (wByQual world)
          near test = [n | n <- found, test n]
          sameDir n = directoryOf (nodeFilePath n) == directoryOf (nodeFilePath owner)
          loneType = length [() | n <- HM.findWithDefault [] (fam, nodeQualifiedName owner) (wByQual world), isTypeNode n] == 1
      in fst <$> (only Exact (firstNonEmpty [near ((== nodeFilePath owner) . nodeFilePath), near sameDir, if loneType then found else []]))

-- Edges ----------------------------------------------------------------------

resolveEdge :: ProjectConfig -> World -> GraphEdge -> Maybe (Text, Confidence)
resolveEdge config world edge = case edgeKind edge of
  Imports -> importTarget
  Inherits -> ids (lookupType world path outer name)
  Implements -> ids (lookupType world path outer name)
  ForeignKey -> sqlTarget
  ReferencesDataKey -> dataKey
  DefinesDataKey -> Nothing
  ReferencesLocaleKey -> Nothing
  -- Haskell constructors and record fields are functions.
  Calls -> reference (if fam == "haskell" then const True else isCallableOrType)
  ReferencesObject -> case receiver of
    Just tag | any (`T.isPrefixOf` tag) ["event:", "api:", "export:"] -> Nothing
    Just "sql" -> sqlTarget
    _ -> reference (const True)
  _ -> Nothing
  where
    path = edgeFilePath edge
    name = edgeTargetName edge
    receiver = edgeReceiver edge
    fam = familyOfPath world path
    ids = fmap (\(node, confidence) -> (nodeId node, confidence))
    source = HM.lookup (edgeSourceId edge) (wById world)
    scope = maybe "" (\n -> if T.isSuffixOf "::module" (nodeId n) then "" else nodeQualifiedName n) source
    outer = case T.breakOnEnd "." scope of
      ("", _) -> ""
      (prefix, _) -> T.dropEnd 1 prefix
    separator = if fam == "perl" then "::" else "."

    importTarget = case resolveImport config world path name of
      [] -> Nothing
      files -> case receiver of
        Just r | (_, original) <- T.breakOn "|" r, original `notElem` ["", "|*"]
               , Just found <- only Exact (exported world files (T.drop 1 original)) -> ids (Just found)
        _ | [file] <- files -> Just (T.pack file <> "::module", Exact)
        _ -> (\file -> (T.pack file <> "::module", Exact)) <$> listToMaybe files

    reference wanted = case receiver of
      Nothing -> bare wanted name
      Just "value" -> either (const Nothing) ids (lookupName world path scope (\n -> nodeKind n /= FieldSymbol || nodeLanguage n == "haskell") name)
      Just "new" -> typed name
      Just "type" -> typed name
      Just "type:field" -> typed name
      -- A method that neither the type nor its supertypes declare may come from
      -- a mixin, so a distinctive name is still worth reporting.
      Just "self" -> (enclosingType >>= \c -> exact (member world c name)) <|> anyMethod
      Just "super" -> maybe Nothing (\c -> exact (firstJust [member world s name | s <- supersOf c])) enclosingType
      Just "?" -> anyMethod
      Just tag
        | T.isPrefixOf "event:" tag -> bare wanted name
        | Just rest <- T.stripPrefix "type:" tag -> case T.splitOn "." rest of
            -- The first segment may be the module that the type comes from.
            m : ty : fields | Just (Namespace _) <- HM.lookup path (wBindings world) >>= HM.lookup m -> viaType (lookupType world path scope (m <> "." <> ty)) fields
            ty : fields -> viaType (lookupType world path scope ty) fields
            [] -> Nothing
        | Just rest <- T.stripPrefix "self." tag -> case enclosingType of
            Just owner -> viaType (Just (owner, Exact)) (T.splitOn "." rest) <|> (if isJust (member world owner (T.takeWhile (/= '.') rest)) then Nothing else anyMethod)
            Nothing -> Nothing
        | otherwise -> qualified tag
    exact = fmap (\n -> (nodeId n, Exact))
    typed ty = ids (lookupType world path scope ty)
    supersOf c = mapMaybe (`HM.lookup` wById world) (HM.findWithDefault [] (nodeId c) (wSupers world))
    firstJust = listToMaybe . mapMaybe id

    bare wanted n = case lookupName world path scope wanted n of
      Left () -> Nothing
      Right (Just found) -> ids (Just found)
      Right Nothing
        -- Java and C# call members of the enclosing type without "this".
        | fam `elem` ["java", "csharp"], Just c <- enclosingType, Just m <- member world c n -> Just (nodeId m, Exact)
        | fam == "sql" -> sqlTarget
        | otherwise -> ids (unique world path (wLoneCallable world) n)

    enclosingType = listToMaybe
      [ n | prefix <- enclosing separator scope
          , n <- preferFile (filter isTypeNode (HM.findWithDefault [] (fam, prefix) (wByQual world))) ]
    preferFile found =
      let here' = filter ((== path) . nodeFilePath) found
          near = filter ((== directoryOf path) . directoryOf . nodeFilePath) found
      in firstNonEmpty ([here', near] ++ [found | length found == 1])

    -- Follow declared field types: receiver.field.field.method
    viaType Nothing _ = Nothing
    viaType (Just (owner, _)) [] = (\n -> (nodeId n, Scoped)) <$> dispatch owner
    viaType (Just (owner, confidence)) (f : fs) = do
      fieldNode <- member world owner f
      ty <- HM.lookup (nodeId fieldNode) (wFieldTypes world)
      viaType (fmap (\(n, _) -> (n, confidence)) (lookupType world (nodeFilePath fieldNode) (nodeQualifiedName owner) ty)) fs
    dispatch owner = member world owner name

    qualified raw =
      let parts = filter (not . T.null) (T.splitOn (if T.isInfixOf "::" raw then "::" else if T.isInfixOf "\\" raw then "\\" else ".") raw)
          bindings = HM.findWithDefault HM.empty path (wBindings world)
          prefixes = [(T.intercalate "." (take n parts), drop n parts) | n <- [length parts, length parts - 1 .. 1]]
          bound = listToMaybe [(b, rest) | (prefix, rest) <- prefixes, Just b <- [HM.lookup prefix bindings]] <|> ((\b -> (b, [])) <$> HM.lookup raw bindings)
          hd = fromMaybe "" (listToMaybe parts)
          inModule files rest = case rest of
            [] -> only Exact (exported world files name)
            [ty] | Just (owner, _) <- only Exact (filter isTypeNode (exported world files ty)) -> (\n -> (n, Exact)) <$> member world owner name
                 | Just (value, _) <- only Exact (exported world files ty) -> valueMember value
            _ -> Nothing
          valueMember value = do
            ty <- HM.lookup (nodeId value) (wFieldTypes world)
            (owner, _) <- lookupType world (nodeFilePath value) "" ty
            (\n -> (n, Scoped)) <$> member world owner name
      in case bound of
           Just (External, _) -> Nothing
           Just (Namespace files, rest) -> ids (inModule files rest) <|> (if fam == "rust" then rustPath parts else Nothing)
           Just (Bound files original, rest)
             | Just (node, _) <- only Exact (exported world files original) ->
                 if isTypeNode node then viaExact node rest else if null rest then ids (valueMember node) else Nothing
             | otherwise -> Nothing
           Nothing
             | fam == "rust", length parts > 1 || hd `elem` ["crate", "super", "self"] -> rustPath parts
             | fam == "perl" -> perlPackage raw
             | fam == "php", length parts > 1 -> (\(n, _) -> (nodeId n, Exact)) <$> (phpType raw >>= \o -> (\m -> (m, Exact)) <$> member world o name)
             | Just owner <- enclosingType, Just f <- member world owner hd, nodeKind f == FieldSymbol, isJust (HM.lookup (nodeId f) (wFieldTypes world)) ->
                 viaType (Just (owner, Exact)) parts
             | Right (Just (value, _)) <- lookupName world path scope (\n -> nodeKind n `elem` [ConstantSymbol, FieldSymbol] || isTypeNode n) hd ->
                 if isTypeNode value then viaExact value (drop 1 parts)
                 else if length parts == 1 then ids (valueMember value) <|> anyMethod else Nothing
             | looksLikeType hd, Just (owner, confidence) <- lookupType world path scope hd ->
                 (\(target, _) -> (target, confidence)) <$> viaExact owner (drop 1 parts)
             -- Globals such as console, JSON or Math are not project symbols.
             | fam == "javascript" || looksLikeType hd -> Nothing
             | otherwise -> anyMethod
    viaExact owner [] = exact (member world owner name)
    viaExact owner (next : rest)
      | Just nested <- member world owner next = if isTypeNode nested then viaExact nested rest else viaType (Just (owner, Exact)) (next : rest)
      | otherwise = Nothing
    looksLikeType = maybe False (isUpper . fst) . T.uncons

    rustPath parts =
      let whole = resolveImport config world path (T.intercalate "::" parts)
          (ownerParts, ty) = (init parts, last parts)
          ownerFiles = if null ownerParts then [] else resolveImport config world path (T.intercalate "::" ownerParts)
      in ids (only Exact (exported world whole name))
           <|> (only Exact (filter isTypeNode (exported world ownerFiles ty)) >>= \(o, _) -> exact (member world o name))
    perlPackage package = case HM.findWithDefault [] ("perl", package <> "::" <> name) (wByQual world) of
      found | Just (node, _) <- only Exact found -> Just (nodeId node, Exact)
      _ -> do
        (owner, _) <- only Exact (filter isTypeNode (HM.findWithDefault [] ("perl", package) (wByQual world)))
        exact (member world owner name)
    phpType raw =
      let (prefix, leaf) = T.breakOnEnd "\\" (T.dropWhile (== '\\') raw)
          files = HM.findWithDefault [] ("php", T.dropEnd 1 prefix) (wPackages world)
      in fst <$> only Exact (filter isTypeNode (exported world files leaf))

    -- The receiver's type is unknown; only a distinctive name says anything.
    anyMethod
      | Set.member name ubiquitousMethods || T.length name < 3 = Nothing
      | otherwise = ids (LazyHM.lookup (fam, name) (wLoneMethod world))

    sqlTarget = ids (only Exact [n | n <- HM.findWithDefault [] ("sql", name) (wByName world), nodeKind n `notElem` [ColumnSymbol, IndexSymbol, TriggerSymbol]])

    dataKey = case HM.lookup name (wWire world) of
      Just [target] -> Just (target, NameOnly)
      _ -> Nothing

-- | Method names of standard containers, strings, promises and the like.
ubiquitousMethods :: Set.Set Text
ubiquitousMethods = Set.fromList
  [ "add", "all", "any", "append", "apply", "build", "call", "catch", "clear", "clone", "close", "collect", "concat", "contains", "copy"
  , "count", "create", "decode", "default", "delete", "encode", "end", "entries", "equals", "error", "exec", "execute", "exists", "exit", "extend"
  , "fetch", "filter", "finally", "find", "first", "flush", "forEach", "format", "from", "get", "group", "has", "hash", "index", "indexOf"
  , "info", "init", "insert", "into", "is_empty", "isEmpty", "items", "iter", "join", "json", "keys", "last", "len", "length", "list", "load"
  , "lock", "log", "lower", "map", "match", "matches", "max", "merge", "min", "name", "new", "next", "of", "on", "open", "parse", "path", "poll", "pop"
  , "post", "print", "push", "put", "query", "read", "reduce", "remove", "render", "replace", "reset", "resolve", "run", "save", "search"
  , "send", "set", "setup", "size", "slice", "sort", "split", "start", "status", "stop", "strip", "test", "text", "then", "toString", "to_string"
  , "trim", "unwrap", "update", "upper", "value", "values", "wait", "warn", "write" ]
