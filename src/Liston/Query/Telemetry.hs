-- | Local usage statistics. The comparison is deliberately simple: the size of
-- an answer against the size of the files it draws from.
module Liston.Query.Telemetry (recordUsage, savingsReport) where

import Control.Exception (IOException, handle)
import Control.Monad (when)
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock.POSIX (getPOSIXTime)
import Liston.Core.Text
import System.Directory (doesFileExist, removeFile)
import System.FilePath ((</>))
import Text.Read (readMaybe)

telemetryFile :: FilePath -> FilePath
telemetryFile root = root </> ".liston" </> "usage-telemetry.tsv"

-- | Statistics must never make a query fail.
recordUsage :: FilePath -> Text -> Int -> Int -> IO ()
recordUsage root tool returned whole = handle (\e -> const (pure ()) (e :: IOException)) $ do
  now <- floor <$> getPOSIXTime :: IO Integer
  BS.appendFile (telemetryFile root) (TE.encodeUtf8 (T.intercalate "\t" [tshow now, tool, tshow returned, tshow whole] <> "\n"))

savingsReport :: FilePath -> Bool -> IO Text
savingsReport root reset = do
  content <- maybe "" id <$> readTextFile (telemetryFile root)
  when reset $ do
    exists <- doesFileExist (telemetryFile root)
    when exists (removeFile (telemetryFile root))
  let rows = mapMaybe parse (T.lines content)
      totals = Map.fromListWith add [(tool, (1 :: Int, returned, max returned whole)) | (tool, returned, whole) <- rows]
      add (a, b, c) (d, e, f :: Int) = (a + d, b + e, c + f)
      (queries, returned', whole') = foldr add (0, 0 :: Int, 0) (Map.elems totals)
  pure $ T.unlines $ if null rows then ["No queries have been recorded for this project yet."] else
    [ "## Token savings", ""
    , tshow queries <> " queries returned about " <> tshow returned' <> " tokens. The files behind those answers hold about " <> tshow whole' <> " tokens, so roughly " <> tshow (whole' - returned') <> " were not read (" <> percent returned' whole' <> ")."
    , "", "| Tool | Queries | Returned | Whole files | Saved |", "|---|---:|---:|---:|---:|" ]
    ++ ["| " <> tool <> " | " <> tshow c <> " | " <> tshow r <> " | " <> tshow w <> " | " <> percent r w <> " |" | (tool, (c, r, w)) <- Map.toList totals]
    ++ ["", "This is an upper estimate: it assumes each file would otherwise have been read in full. Four characters count as one token."]
    ++ ["The statistics have been reset." | reset]
  where
    percent r w = tshow (if w <= 0 then 0 else (100 * (w - r)) `div` w) <> "%"
    parse line = case T.splitOn "\t" line of
      [_, tool, returned, whole] -> (,,) tool <$> readMaybe (T.unpack returned) <*> readMaybe (T.unpack whole)
      _ -> Nothing
