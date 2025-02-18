{-# LANGUAGE NoImplicitPrelude #-}

module Main where

import BNFC.Prelude

import BNFC.Main (bnfcArgsSilent)
import Paths_BNFC3 (getDataDir)

main :: IO ()
main = do
  dir <- getDataDir
  mapM_ (generate dir) examples
  mapM_ (generateFunctor dir) examples
  mapM_ (generateGadt dir) examples

generate :: FilePath -> FilePath -> IO ()
generate dir testName = bnfcArgsSilent ["haskell", fileName, "-o", outDir, "-d"] >> pure ()
 where
  fileName = dir </> "examples" </> testName <.> "cf"
  outDir = dir </> "test/haskell/printer/printer-test/srcNormal"

generateFunctor :: FilePath -> FilePath -> IO ()
generateFunctor dir testName = bnfcArgsSilent ["haskell", fileName, "-o", outDir, "-d", "--functor"] >> pure ()
 where
  fileName = dir </> "examples" </> testName <.> "cf"
  outDir = dir </> "test/haskell/printer/printer-test/srcFunctor"

generateGadt :: FilePath -> FilePath -> IO ()
generateGadt dir testName = bnfcArgsSilent ["haskell", fileName, "-o", outDir, "-d", "--gadt"] >> pure ()
 where
  fileName = dir </> "examples" </> testName <.> "cf"
  outDir = dir </> "test/haskell/printer/printer-test/srcGadt"

examples :: [String]
examples =
  [ "Alfa/Alfa"
  , "C/C"
  , "C/C4"
  , "Calc/Calc"
  , "Cpp/Cpp"
  , "Cubicaltt/Cubicaltt"
  , "GF/GF"
  , "Haskell-core/Core"
  , "Javalette/JavaletteLight"
  , "LBNF/LBNF"
  , "OCL/OCL"
  , "Prolog/Prolog"
  ]
