module Main where

import BNFC.Main  (bnfcArgs)
import Paths_BNFC3 (getDataFileName)

main :: IO ()
main = do
  filename <- getDataFileName "src/BNFC.cf"
  bnfcArgs [ filename ]
