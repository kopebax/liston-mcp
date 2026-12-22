{-# LANGUAGE StrictData #-}

-- | Core domain types for Liston's code and data knowledge graph.
-- This module deliberately has no MCP, parser, or database dependencies.
module Liston.Core.Types
  ( SymbolKind(..)
  , RelationKind(..)
  , Confidence(..)
  , GraphNode(..)
  , GraphEdge(..)
  , FileKind(..)
  , FileRecord(..)
  , LocaleMessage(..)
  , LocaleIssue(..)
  , LocaleIssueKind(..)
  , isTestPath
  ) where

import Data.Char (toLower)
import Data.Text (Text)
import qualified Data.Text as T
import System.FilePath (splitDirectories, takeBaseName)

-- | Symbols extracted from supported source languages and data files.
data SymbolKind
  = FileSymbol
  | ModuleSymbol
  | PackageSymbol
  | ClassSymbol
  | TypeClassInstanceSymbol
  | InterfaceSymbol
  | StructSymbol
  | EnumSymbol
  | TraitSymbol
  | FunctionSymbol
  | MethodSymbol
  | FieldSymbol
  | ConstantSymbol
  | TypeSymbol
  | TableSymbol
  | ViewSymbol
  | ProcedureSymbol
  | ColumnSymbol
  | TriggerSymbol
  | IndexSymbol
  | SchemaSymbol
  | SequenceSymbol
  | DataRecordSymbol
  | DataKeySymbol
  | LocaleMessageSymbol
  deriving (Eq, Ord, Show, Read, Enum, Bounded)

-- | Directed graph relationships. Data/locale relationships are first-class:
-- they are not represented as ordinary function calls.
data RelationKind
  = Calls
  | Imports
  | Inherits
  | Implements
  | ReferencesObject
  | ForeignKey
  | Contains
  | ReferencesDataKey
  | DefinesDataKey
  | ReferencesLocaleKey
  | DefinesLocaleMessage
  | HasLocaleTranslation
  | HasPlaceholderMismatch
  deriving (Eq, Ord, Show, Read, Enum, Bounded)

-- | How a relationship was established, strongest first.
data Confidence
  = Exact      -- ^ proven by lexical scope, an import binding or containment
  | Scoped     -- ^ derived from a declared type, package or matching contract
  | NameOnly   -- ^ the only declaration with that name; no binding evidence
  | Heuristic  -- ^ unresolved, or matched on a literal only
  deriving (Eq, Ord, Show, Read, Enum, Bounded)

data GraphNode = GraphNode
  { nodeId          :: Text
  , nodeName        :: Text
  , nodeQualifiedName :: Text
  , nodeKind        :: SymbolKind
  , nodeFilePath    :: FilePath
  , nodeStartLine   :: Int
  , nodeEndLine     :: Int
  , nodeSignature   :: Text
  , nodeLanguage    :: Text
  , nodeDocComment  :: Text
  } deriving (Eq, Show)

data GraphEdge = GraphEdge
  { edgeSourceId    :: Text
  , edgeTargetName  :: Text
  , edgeTargetId    :: Maybe Text
  , edgeKind        :: RelationKind
  , edgeFilePath    :: FilePath
  , edgeLine        :: Int
  , edgeReceiver    :: Maybe Text
  , edgeConfidence  :: Confidence
  } deriving (Eq, Show)

data FileKind
  = SourceFile
  | JsonDataFile
  | GettextPoFile
  deriving (Eq, Ord, Show, Read, Enum, Bounded)

data FileRecord = FileRecord
  { fileRecordPath   :: FilePath
  , fileRecordKind   :: FileKind
  , fileRecordHash   :: Text
  , fileRecordMtime  :: Integer
  , fileRecordSize   :: Integer
  } deriving (Eq, Show)

data LocaleMessage = LocaleMessage
  { localeMessageKey :: Text
  , localeMessageContext :: Maybe Text
  , localeMessagePluralKey :: Maybe Text
  , localeMessageLocale :: Text
  , localeMessageText :: Text
  , localeMessagePluralForms :: [Text]
  , localeMessagePlaceholders :: [Text]
  , localeMessageFile :: FilePath
  , localeMessageLine :: Maybe Int
  } deriving (Eq, Show)

data LocaleIssueKind
  = MissingTranslation
  | UnusedTranslation
  | MissingLocaleKey
  | PlaceholderMismatch
  | DuplicateLocaleKey
  | EmptyTranslation
  | InvalidPluralForms
  deriving (Eq, Ord, Show, Read, Enum, Bounded)

data LocaleIssue = LocaleIssue
  { localeIssueKind :: LocaleIssueKind
  , localeIssueKey :: Text
  , localeIssueLocale :: Maybe Text
  , localeIssueFile :: Maybe FilePath
  , localeIssueLine :: Maybe Int
  , localeIssueDetails :: Text
  } deriving (Eq, Show)

isTestPath :: FilePath -> Bool
isTestPath path = any (`elem` ["test", "tests", "spec", "specs", "__tests__", "testing", "e2e"]) (map (map toLower) directories)
  || any (`T.isPrefixOf` base) ["test_", "test-"] || any (`T.isSuffixOf` base) ["_test", "_spec", ".test", ".spec", "-test"]
  || any (`T.isSuffixOf` raw) ["Test", "Tests", "Spec", "IT", "TestCase"]
  || T.isSuffixOf ".bats" (T.pack path) || T.isSuffixOf ".t" (T.pack path) || base == "conftest"
  where
    directories = let parts = splitDirectories path in if null parts then [] else init parts
    raw = T.pack (takeBaseName path)
    base = T.toLower raw
