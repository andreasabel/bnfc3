module BNFC.Main (bnfc, bnfcArgs, module X) where

-- (Options (..), getOptInput, getOptInputGo, isDryRun, options')

import BNFC.Interface
import BNFC.Prelude
import System.Environment (getArgs)

import Commands as X (Command (..), CommandResult (..))
import Commands.Check as X (CheckResult, runCheck)
import Commands.Compile as X (CompileResult, runCompile)
import Commands.List as X (ListResult, runList)
import Options

-- type Err = Either String

-- | BNFC main.
bnfc :: IO ()
bnfc = getArgs >>= bnfcArgs >> pure ()

-- | Entrypoint with argument vector.
bnfcArgs :: [String] -> IO CommandResult
bnfcArgs s =
  options' s >>= \case
    Check opts -> runCheck opts <&> CheckResult
    Compile compileOpts backendOpts -> runCompile compileOpts backendOpts <&> CompileResult
    List opts -> runList opts <&> ListResult
