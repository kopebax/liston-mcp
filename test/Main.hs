module Main (main) where

import DataSpec
import GHC.IO.Encoding (setLocaleEncoding, utf8)
import Harness
import IndexSpec
import LanguageSpec
import ServerSpec
import System.Environment (getArgs)
import ToolSpec

main :: IO ()
main = do
  setLocaleEncoding utf8
  -- Arguments select tests whose name contains one of them.
  wanted <- getArgs
  runTests wanted (dataTests ++ languageTests ++ indexTests ++ toolTests ++ serverTests)
