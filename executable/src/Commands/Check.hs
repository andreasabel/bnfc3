{-# LANGUAGE OverloadedStrings #-}

-- | @bnfc check@ command
module Commands.Check where

import BNFC.Abs
import BNFC.Check
import BNFC.Par (myLexer, pGrammar)
import BNFC.Prelude
import Options.Applicative

import Commands.Utils

newtype CheckOptions = CheckOptions
  { file :: FilePath
  }

type CheckCmdResult = Bool

parseCheckOptions :: Parser CheckOptions
parseCheckOptions = CheckOptions <$> oInput
 where
  oInput =
    strArgument
      $ metavar "GRAMMARFILE"
      <> action "file"
      <> help "The LBNF grammar file."

runCheck :: CheckOptions -> IO (CheckCmdResult, [Text])
runCheck opts = runCommandM (runCheck' opts)

runCheck' :: CheckOptions -> CommandM CheckCmdResult
runCheck' opts = do
  f <- lift $ parseFile $ file opts
  output $ "Checking " <> (pack $ file opts)
  result <- handleCheckResult (file opts) (checkGrammarNoBackend f)
  ruler2
  case result of
    Just _ -> output "Check successful" >> pure True
    Nothing -> output "Check failed due to previous errors" >> pure False
