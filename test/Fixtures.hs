-- | Compact assertions over an indexed fixture project.
module Fixtures (Expect(..), expectations, snapshotOf, tool, toolWith) where

import qualified Data.Aeson as A
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import Control.Monad (forM_)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import Harness
import Liston.Core.Types
import Liston.Index.Service
import Liston.MCP.Tools
import Liston.Query.Graph

data Expect
  = Edge Text RelationKind Text Confidence   -- ^ source ID, relation, target ID
  | NoLink Text Text                         -- ^ source ID must not link to target ID
  | Outside Text Text                        -- ^ a call with this name that stays unresolved
  | Has Text SymbolKind                      -- ^ node ID and kind
  | HasNot Text
  | Doc Text Text
  | Signature Text Text
  | Span Text Int Int
  | Tagged Text Text Text                    -- ^ source ID, receiver tag, target name

snapshotOf :: FilePath -> IO Snapshot
snapshotOf root = newIndexer >>= \indexer -> refresh indexer False root

expectations :: String -> [(FilePath, Text)] -> [Expect] -> Test
expectations name files wanted = test name $ \report -> withProject files $ \root -> do
  snapshot <- snapshotOf root
  let graph = snapGraph snapshot
      from source = [e | e <- gEdges graph, edgeSourceId e == source]
      brief e = (edgeKind e, edgeTargetName e, edgeTargetId e, edgeReceiver e, edgeConfidence e)
      node' ident = Map.lookup ident (gNodes graph)
      present ident action = maybe (report ("no node " ++ show ident ++ "; have " ++ show (filter (T.isPrefixOf (fst (T.breakOn "::" ident))) (Map.keys (gNodes graph))))) action (node' ident)
  equal report "files parse" [] (statErrors (snapStats snapshot))
  forM_ wanted $ \case
    Edge source kind target confidence ->
      check report ("missing " ++ T.unpack source ++ " --" ++ show kind ++ "/" ++ show confidence ++ "--> " ++ T.unpack target ++ "\n      has " ++ show (map brief (from source)))
        (any (\e -> edgeKind e == kind && edgeTargetId e == Just target && edgeConfidence e == confidence) (from source))
    NoLink source target -> check report ("unwanted link " ++ show (source, target)) (all ((/= Just target) . edgeTargetId) (from source))
    Outside source called -> check report ("expected an unresolved call " ++ show (source, called) ++ "\n      has " ++ show (map brief (from source)))
      (let es = [e | e <- from source, edgeTargetName e == called, edgeKind e == Calls] in not (null es) && not (any (isJust . edgeTargetId) es))
    Has ident kind -> present ident (equal report ("kind of " ++ T.unpack ident) kind . nodeKind)
    HasNot ident -> check report ("unwanted node " ++ show ident) (not (isJust (node' ident)))
    Doc ident doc -> present ident (equal report ("doc of " ++ T.unpack ident) doc . nodeDocComment)
    Signature ident signature -> present ident (equal report ("signature of " ++ T.unpack ident) signature . nodeSignature)
    Span ident start end -> present ident (\n -> equal report ("lines of " ++ T.unpack ident) (start, end) (nodeStartLine n, nodeEndLine n))
    Tagged source tag target -> check report ("missing " ++ show (source, tag, target) ++ "\n      has " ++ show (map brief (from source)))
      (any (\e -> edgeReceiver e == Just tag && edgeTargetName e == target) (from source))

-- | Call a tool on a project and return its text, whether or not it is an error.
tool :: FilePath -> Text -> [(Text, A.Value)] -> IO Text
tool root name arguments = newIndexer >>= \indexer -> toolWith indexer root name arguments

toolWith :: Indexer -> FilePath -> Text -> [(Text, A.Value)] -> IO Text
toolWith indexer root name arguments = either ("ERROR: " <>) id <$> callTool (ToolEnv indexer root) name (KM.fromList [(K.fromText k, v) | (k, v) <- arguments])
