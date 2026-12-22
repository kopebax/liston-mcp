-- | Which project a directory belongs to.
module Liston.Index.Project (currentProject) where

import System.Directory
import System.FilePath (takeDirectory, (</>))

-- | The enclosing repository or indexed directory, and whether there is one.
-- A repository in the home directory itself holds dotfiles, not a project.
currentProject :: FilePath -> IO (FilePath, Bool)
currentProject start = do
  home <- getHomeDirectory >>= canonicalizePath
  directory <- canonicalizePath start
  let ancestors = takeWhile (\d -> d /= home && takeDirectory d /= d) (iterate takeDirectory directory)
      marked d = (||) <$> doesPathExist (d </> ".git") <*> doesFileExist (d </> ".liston" </> "graph.sqlite")
      search = \case
        [] -> pure (directory, False)
        d : rest -> marked d >>= \yes -> if yes then pure (d, True) else search rest
  search ancestors
