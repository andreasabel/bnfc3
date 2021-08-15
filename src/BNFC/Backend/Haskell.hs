{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeFamilies #-}

module BNFC.Backend.Haskell where

import BNFC.CF
import BNFC.Prelude

import BNFC.Options.GlobalOptions
import BNFC.Options.Target

import BNFC.Backend.CommonInterface.Backend

import BNFC.Backend.Haskell.AbstractSyntax
import BNFC.Backend.Haskell.InitState
import BNFC.Backend.Haskell.Lexer
import BNFC.Backend.Haskell.Options
import BNFC.Backend.Haskell.Parser
import BNFC.Backend.Haskell.Printer
import BNFC.Backend.Haskell.State

import Control.Monad.Except
import Control.Monad.State

import Options.Applicative

instance Backend 'TargetHaskell where
  type BackendOptions 'TargetHaskell = HaskellBackendOptions
  type BackendState 'TargetHaskell = HaskellBackendState
  parseOpts :: Parser HaskellBackendOptions
  parseOpts = haskellParser
  initState :: LBNF -> GlobalOptions -> BackendOptions 'TargetHaskell -> Except String (BackendState 'TargetHaskell)
  initState = haskellInitState
  lexer :: LBNF -> State (BackendState 'TargetHaskell) Result
  lexer = haskellLexer
  parser :: LBNF -> State (BackendState 'TargetHaskell) Result
  parser = undefined
  abstractSyntax :: LBNF -> State (BackendState 'TargetHaskell) Result
  abstractSyntax = haskellAbstractSyntax
  printer :: LBNF -> State (BackendState 'TargetHaskell) Result
  printer = haskellPrinter
  makefile :: LBNF -> State (BackendState 'TargetHaskell) Result
  makefile = undefined
