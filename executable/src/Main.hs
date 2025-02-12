module Main where

import BNFC.Prelude

-- (Options (..), getOptInput, getOptInputGo, isDryRun, options')

import System.Environment (getArgs)

import BNFC.Commands
import BNFC.Commands.Check (runCheck)
import BNFC.Commands.Compile (runCompile)
import BNFC.Options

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
    ListBackends -> return ()
