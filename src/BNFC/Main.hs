{-# LANGUAGE RecordWildCards #-}

module BNFC.Main where

import Control.Monad ((<=<))
import System.Environment (getArgs)
import System.Exit (die)

import BNFC.Options (Options(..), options')

import BNFC.Abs   (Grammar)
import BNFC.Par   (myLexer, pGrammar)
import BNFC.Print (printTree)

type Err = Either String

-- | BNFC main.

bnfc :: IO ()
bnfc = bnfcArgs =<< getArgs

-- | Entrypoint with argument vector.

bnfcArgs :: [String] -> IO ()
bnfcArgs = bnfcOptions <=< options'

-- | Entrypoint with parsed options.

bnfcOptions :: Options -> IO ()
bnfcOptions opts@Options{..} = do
  grammar <- parseFile optInput
  putStrLn . printTree $ grammar

parseFile :: FilePath -> IO Grammar
parseFile filename = dieIfError . pGrammar . myLexer =<< readFile filename

-- * Utilities

dieIfError :: Err a -> IO a
dieIfError = either die return

-- die :: String -> IO ()
-- die err = do
--   putStrLn err
--   exitFailure
