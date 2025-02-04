module Main where

import ParCore
import System
import TestCore

main :: IO ()
main = do
  x : _ <- getArgs
  runFile pModule x
