{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeFamilies #-}

module BNFC.Backend.Haskell where

import BNFC.CF
import BNFC.Prelude hiding (option)

import BNFC.Options

import BNFC.Types.Position

import BNFC.Backend.CommonInterface.Backend

import BNFC.Backend.Haskell.AbstractSyntax
import BNFC.Backend.Haskell.Printer

import Control.Monad.State

import Control.Applicative ((<*>))

import Options.Applicative

instance Backend 'TargetHaskell where
  type BackendOptions 'TargetHaskell = HaskellBackendOptions
  type BackendState 'TargetHaskell = HaskellBackendState
  parseOpts :: Parser HaskellBackendOptions
  parseOpts = haskellParser
  initState  :: SharedOptions -> BackendOptions 'TargetHaskell -> BackendState 'TargetHaskell
  initState = undefined
  lexer :: LBNF -> State (BackendState 'TargetHaskell) Result
  lexer = undefined
  parser :: LBNF -> State (BackendState 'TargetHaskell) Result
  parser = undefined
  abstractSyntax :: LBNF -> State (BackendState 'TargetHaskell) Result
  abstractSyntax = undefined
  printer :: LBNF -> State (BackendState 'TargetHaskell) Result
  printer = undefined
  makefile :: State (BackendState 'TargetHaskell) Result
  makefile = undefined

data HaskellBackendOptions = HaskellOpts
  { inDir     :: Bool
  , functor   :: Bool
  , generic   :: Bool
  , tokenText :: Bool
  , glr       :: String -- deprecated
  , xml       :: Int
  , agda      :: Bool
  }

haskellParser :: Parser HaskellBackendOptions
haskellParser = HaskellOpts

    -- inDir option
    <$> switch
          ( short 'd'
         <> help "Put Haskell code in modules LANG.* instead of LANG* (recommended)" )

    -- fucntor option
    <*> switch
          ( long "functor"
         <> help "Make the AST a functor and use it to store the position of the nodes" )

    -- generic option
    <*> switch
          ( long "generic"
         <> help "Derive Data, Generic, and Typeable instances for AST types" )

    -- tokenText option
    <*> switch
          ( long "token-text"
         <> help "Use Text in Alex lexer" )

    -- glr option
    <*> strOption
          ( long "glr"
         <> help "Output Happy GLR parser [deprecated]" )

    -- xml option
    <*> option auto
          ( long "xml"
         <> help "Also generate a DTD and an XML printer"
         <> showDefault
         <> value 0
         <> metavar "INT" )

    -- agda option
    <*> switch
          ( long "agda"
         <> help "Also generate Agda bindings for the abstract syntax" )

data HaskellBackendState = HaskellSt
  { filterLabels :: ASTRules
  , astRulesAbstract :: ASTRules
  , astRulesPrinter :: Map Cat (Map Label (Integer, WithPosition ARuleRHS))
  }
