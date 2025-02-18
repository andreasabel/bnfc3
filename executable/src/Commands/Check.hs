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

{-
runCheck :: CheckOptions -> IO CheckResult
runCheck opts = do
  file <- parseFile $ file opts
  let (messages, eitherLbnf) = checkGrammarNoBackend file
      warnings = checkWarnings messages
      errs = checkDeferredErrors messages
  putStrLn "Checking grammar file..."
  if null warnings
    then
      putStrLn "No warnings"
    else do
      ruler2
      putStrLn "Warnings:"
      mapM_ (putStrLn . showError) warnings
  if null errs
    then do
      ruler
      putStrLn "No errors"
    else do
      ruler2
      putStrLn "Errors:"
      mapM_ (putStrLn . showError) errs
  case eitherLbnf of
    Left fatal -> do
      ruler
      putStrLn "Fatal error"
      putStrLn (showError fatal)
    Right _ -> do
      ruler
      putStrLn "No fatal errors"
  ruler
  putStrLn "Check complete. Haha."
  pure ()
 where
  ruler = putStrLn $ replicate 70 '-'
  ruler2 = putStrLn $ replicate 70 '='
  showError err = concat [file opts, ":", show $ pretty err]-}
