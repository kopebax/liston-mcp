module Liston.Core.Version (version) where

import Data.Text (Text)
import qualified Data.Text as T
import Data.Version (showVersion)
import qualified Paths_liston_mcp as Paths

version :: Text
version = T.pack (showVersion Paths.version)
