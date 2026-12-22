module Main (main) where

import Control.Exception (IOException, handleJust)
import qualified Data.Text as T
import GHC.IO.Encoding (setLocaleEncoding, utf8)
import Liston.Core.Version (version)
import Liston.Hooks.Guard (runHookGuard)
import Liston.Hooks.Install (install, uninstall)
import Liston.Runtime.Options
import Liston.Runtime.Server (serve)
import System.Environment (getArgs)
import System.Exit (die)
import System.IO.Error (ioeGetErrorString, isUserError)

main :: IO ()
main = do
  setLocaleEncoding utf8
  arguments <- getArgs
  handleJust userMessage die $ case parseCommand arguments of
    Left problem -> die problem
    Right command -> case command of
      Serve root -> serve root
      Install -> install
      Uninstall -> uninstall
      HookGuard -> runHookGuard
      ShowVersion -> putStrLn ("Liston " ++ T.unpack version)
      ShowHelp -> putStr usage

userMessage :: IOException -> Maybe String
userMessage e = if isUserError e then Just (ioeGetErrorString e) else Nothing
