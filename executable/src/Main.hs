module Main where

import BNFC.Prelude
-- (Options (..), getOptInput, getOptInputGo, isDryRun, options')

import System.Environment (getArgs)

import Commands
import Commands.Check (runCheck)
import Commands.Compile (runCompile)
import Commands.List (runList)
import Options

-- type Err = Either String

-- | BNFC main.
main :: IO ()
main = bnfcArgs =<< getArgs

-- | Entrypoint with argument vector.
bnfcArgs :: [String] -> IO ()
bnfcArgs s =
  options' s >>= \case
    Check opts -> runCheck opts
    Compile compileOpts backendOpts -> runCompile compileOpts backendOpts
    List opts -> runList opts
