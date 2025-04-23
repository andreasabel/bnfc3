module BNFC.Main (bnfc, bnfcArgs, bnfcArgsSilent, module X) where

import BNFC.Prelude
import Data.Text.IO qualified as T
import System.Environment (getArgs)

import Commands as X (Command (..), CommandResult (..))
import Commands.Check as X (CheckCmdResult, runCheck)
import Commands.Compile as X (CompileResult (..), runCompile)
import Commands.List as X (ListResult, runList)
import Options

-- | BNFC main.
bnfc :: IO ()
bnfc = getArgs >>= bnfcArgs >> pure ()

-- | Entrypoint with argument vector, giving results and messages. Messages are also printed to stdout.
bnfcArgs :: [String] -> IO (CommandResult, [Text])
bnfcArgs args = bnfcArgsSilent args >>=/ printResult . snd

-- | Entrypoint with argument vector, giving results and messages. Messages are not printed to stdout.
bnfcArgsSilent :: [String] -> IO (CommandResult, [Text])
bnfcArgsSilent s =
  parseOptions s >>= \case
    Check opts -> runCheck opts <&> mapFst CheckCmdResult
    Compile compileOpts backendOpts -> runCompile compileOpts backendOpts <&> mapFst CompileResult
    List opts -> runList opts <&> mapFst ListResult

-- | Prints the result of a command.
printResult :: [Text] -> IO ()
printResult msgs = mapM_ T.putStrLn msgs
