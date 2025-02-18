module BNFC.Main (bnfc, bnfcArgs, module X) where

-- (Options (..), getOptInput, getOptInputGo, isDryRun, options')

import BNFC.Prelude
import Data.Text.IO qualified as T
import System.Environment (getArgs)

import Commands as X (Command (..), CommandResult (..))
import Commands.Check as X (CheckCmdResult, runCheck)
import Commands.Compile as X (CompileResult, runCompile)
import Commands.List as X (ListResult, runList)
import Options

-- type Err = Either String

-- | BNFC main.
bnfc :: IO ()
bnfc = getArgs >>= bnfcArgs >> pure ()

bnfcArgs :: [String] -> IO (CommandResult, [Text])
bnfcArgs args = bnfcArgsSilent args >>=/ printResult

-- | Entrypoint with argument vector.
bnfcArgsSilent :: [String] -> IO (CommandResult, [Text])
bnfcArgsSilent s =
  options' s >>= \case
    Check opts -> runCheck opts <&> mapFst CheckCmdResult
    Compile compileOpts backendOpts -> runCompile compileOpts backendOpts <&> mapFst CompileResult
    List opts -> runList opts <&> \x -> (ListResult x, [])

printResult :: (a, [Text]) -> IO ()
printResult (_, msgs) = mapM_ T.putStrLn msgs
