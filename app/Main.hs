module Main (main) where

import Lib
import System.Environment

main :: IO ()
main = do
  args <- getArgs
  case args of
    [filePath] -> processFile filePath
    _ -> putStrLn "Usage: hera-lint <file-path>"
