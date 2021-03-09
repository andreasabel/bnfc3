{-# LANGUAGE RecordWildCards #-}

module BNFC.Main where

import BNFC.Prelude

import System.Environment (getArgs)
import System.Exit (die, exitFailure, exitSuccess)

import BNFC.CF
import BNFC.Options (Options(..), options')

import BNFC.Abs        (Grammar)
import BNFC.Par        (myLexer, pGrammar)
import BNFC.Print      (printTree)
import System.FilePath (takeBaseName)

import BNFC.Check.Run (checkGrammar)

import BNFC.Backend.Haskell.AbstractSyntax
import BNFC.Backend.Haskell.Printer

type Err = Either String

-- | BNFC main.

bnfc :: IO ()
bnfc = bnfcArgs =<< getArgs

-- | Entrypoint with argument vector.

bnfcArgs :: [String] -> IO ()
bnfcArgs = execRun <=< runBnfcArgs

-- | Entrypoint with parsed options.

bnfcOptions :: Options -> IO ()
bnfcOptions = execRun <=< runBnfcOptions

-- | Entrypoint with parsed options and parsed grammar.

bnfcGrammar :: Options -> Grammar -> IO ()
bnfcGrammar opts = execRun . runBnfcGrammar opts

-- * Entrypoints that do not 'exitFailure' unless I/O errors or options errors (TODO: also handle option errors).

type Msgs = [String]

execRun :: (Bool, Msgs) -> IO ()
execRun (success, msgs) = do
  mapM_ putStrLn msgs
  if success then exitSuccess else exitFailure

-- | Entrypoint with argument vector.

runBnfcArgs :: [String] -> IO (Bool, Msgs)
runBnfcArgs = runBnfcOptions <=< options'

-- | Entrypoint with parsed options.

runBnfcOptions :: Options -> IO (Bool, Msgs)
runBnfcOptions opts@Options{..} = runBnfcGrammar opts <$> parseFile optInput

-- | Entrypoint with parsed options and grammar.

runBnfcGrammar :: Options -> Grammar -> (Bool, Msgs)
runBnfcGrammar opts@Options{..} grammar = runWriter $ do
  output $ unwords ["Checking", optInput]
  ruler2
  -- output . printTree $ grammar
  unless (null warns) $ do
    output $ "Warnings"
    ruler
    mapM_ (output . show) warns
    ruler
  unless (null errs) $ do
    output $ "Errors"
    ruler
    mapM_ (output . show) errs
    ruler
  case result of
    Left fatal -> do
      output "Fatal error:"
      output $ show fatal
      return False
    Right res -> do
      output $ "Result: "
                ++ if null errs then "PASS \n"
            --  ++ cf2abs res (takeBaseName optInput) else "FAIL"
                ++ printer2string res (takeBaseName optInput) else "FAIL"
      ruler
      -- output $ show res
      return $ null errs

  where
  (warns, errs, result) = checkGrammar grammar
  output s = tell [s]
  ruler  = output $ replicate 70 '-'
  ruler2 = output $ replicate 70 '='

-- temporary function to produce abstract syntax
getAbs :: LBNF -> String
getAbs res = undefined

parseFile :: FilePath -> IO Grammar
parseFile filename = dieIfError . pGrammar . myLexer =<< readFile filename

-- * Utilities

dieIfError :: Err a -> IO a
dieIfError = either die return

-- die :: String -> IO ()
-- die err = do
--   putStrLn err
--   exitFailure
