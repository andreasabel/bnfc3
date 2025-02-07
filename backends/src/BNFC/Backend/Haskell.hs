{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeFamilies #-}

module BNFC.Backend.Haskell where

import BNFC.CF
import BNFC.Interface.Backend
import BNFC.Interface.GlobalOptions
import BNFC.Interface.Manifest
import BNFC.Interface.Rename (Pattern (..), Rule (..), Transform (..))
import BNFC.Prelude
import Options.Applicative

import BNFC.Backend.Haskell.AbstractSyntax
import BNFC.Backend.Haskell.GADT.AbstractSyntax
import BNFC.Backend.Haskell.InitState
import BNFC.Backend.Haskell.Lexer
import BNFC.Backend.Haskell.Makefile
import BNFC.Backend.Haskell.Options
import BNFC.Backend.Haskell.Parser
import BNFC.Backend.Haskell.Printer
import BNFC.Backend.Haskell.State
import BNFC.Backend.Haskell.Test
import BNFC.Backends.Internal (Backends (Haskell))

instance Backend 'Haskell where
  type BackendOptions 'Haskell = HaskellBackendOptions
  type BackendState 'Haskell = HaskellBackendState
  manifest =
    Manifest
      { name = "Haskell"
      , invokeBy = "haskell"
      , description = "Output Haskell code for use with Alex and Happy"
      , kind = [Parser, Lexer]
      }
  renameLabel :: Rule
  renameLabel = Accept
  renameDefine :: Rule
  renameDefine = Accept
  renameCategory :: Rule
  renameCategory = Modifying Always (Prepending "Cat")
  parseOpts :: Parser HaskellBackendOptions
  parseOpts = haskellOptionsParser
  initState
    :: LBNF
    -> GlobalOptions
    -> BackendOptions 'Haskell
    -> Except String (BackendState 'Haskell)
  initState = haskellInitState
  abstractSyntax :: LBNF -> State (BackendState 'Haskell) Result
  abstractSyntax lbnf = do
    st <- get
    if gadt $ haskellOpts st
      then haskellAbstractSyntaxGADT lbnf
      else haskellAbstractSyntax lbnf
  printer :: LBNF -> State (BackendState 'Haskell) Result
  printer = haskellPrinter
  lexer :: LBNF -> State (BackendState 'Haskell) Result
  lexer = haskellLexer
  parser :: LBNF -> State (BackendState 'Haskell) Result
  parser = haskellParser
  parserTest :: LBNF -> State (BackendState 'Haskell) Result
  parserTest = haskellParserTest
  makefile :: LBNF -> State (BackendState 'Haskell) Result
  makefile = haskellmakefile
