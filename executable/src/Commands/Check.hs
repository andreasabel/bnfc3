{-# LANGUAGE OverloadedStrings #-}

-- | @bnfc check@ command
module Commands.Check where

import BNFC.Check
import BNFC.Prelude
import Options.Applicative

import Commands.Utils

newtype CheckCmdOptions = CheckCmdOptions
  { file :: FilePath
  }

type CheckCmdResult = Bool

parseCheckOptions :: Parser CheckCmdOptions
parseCheckOptions = CheckCmdOptions <$> oInput
 where
  oInput =
    strArgument
      $ metavar "GRAMMARFILE"
      <> action "file"
      <> help "The LBNF grammar file."

runCheck :: CheckCmdOptions -> IO (CheckCmdResult, [Text])
runCheck opts = runCommandM (runCheck' opts)

runCheck' :: CheckCmdOptions -> CommandM CheckCmdResult
runCheck' opts = do
  f <- lift $ parseFile $ file opts
  output $ "Checking " <> (pack $ file opts)
  result <- handleCheckResult (file opts) (checkGrammarNoBackend defaultCheckOptions f)
  ruler2
  case result of
    Just _ -> output "Check successful" >> pure True
    Nothing -> output "Check failed due to previous errors" >> pure False
