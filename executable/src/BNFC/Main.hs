module BNFC.Main where

-- (Options (..), getOptInput, getOptInputGo, isDryRun, options')

import BNFC.Interface.Backend (Result)
import BNFC.Prelude
import System.Environment (getArgs)

import Commands
import Commands.Check (runCheck)
import Commands.Compile (runCompile, runCompileResults)
import Commands.List (runList)
import Options

-- type Err = Either String

-- | BNFC main.
bnfc :: IO ()
bnfc = bnfcArgs =<< getArgs

-- | Entrypoint with argument vector.
bnfcArgs :: [String] -> IO ()
bnfcArgs s =
  options' s >>= \case
    Check opts -> runCheck opts
    Compile compileOpts backendOpts -> runCompile compileOpts backendOpts
    List opts -> runList opts

runBnfcCompileArgs :: [String] -> IO ((Maybe Result, Maybe FilePath), [String])
runBnfcCompileArgs s =
  options' s >>= \case
    Compile compileOpts backendOpts -> runCompileResults compileOpts backendOpts
    _ -> error "runBnfcCompileArgs: no compile command given"
