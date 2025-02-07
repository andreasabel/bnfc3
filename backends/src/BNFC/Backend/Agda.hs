{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeFamilies #-}

module BNFC.Backend.Agda where

import BNFC.CF
import BNFC.Interface.Backend
import BNFC.Interface.GlobalOptions
import BNFC.Interface.Manifest
import BNFC.Prelude
import Options.Applicative

import BNFC.Backend.Agda.AbstractSyntax
import BNFC.Backend.Agda.InitState
import BNFC.Backend.Agda.Lexer
import BNFC.Backend.Agda.Makefile
import BNFC.Backend.Agda.Options
import BNFC.Backend.Agda.Parser
import BNFC.Backend.Agda.Printer
import BNFC.Backend.Agda.State
import BNFC.Backend.Agda.Test
import BNFC.Backends.Internal (Backends (Agda))

instance Backend 'Agda where
  type BackendOptions 'Agda = AgdaBackendOptions
  type BackendState 'Agda = AgdaBackendState
  parseOpts :: Parser AgdaBackendOptions
  parseOpts = agdaOptionsParser

  manifest =
    Manifest
      { name = "Agda"
      , invokeBy = "agda"
      , description =
          "Output Haskell code for use with Alex and Happy together with Agda bindings for AST, parser and printer"
      , kind = [Parser, Lexer]
      }
  initState
    :: LBNF -> GlobalOptions -> BackendOptions 'Agda -> Except String (BackendState 'Agda)
  initState = agdaInitState
  abstractSyntax :: LBNF -> State (BackendState 'Agda) Result
  abstractSyntax = agdaAbstractSyntax
  printer :: LBNF -> State (BackendState 'Agda) Result
  printer = agdaPrinter
  lexer :: LBNF -> State (BackendState 'Agda) Result
  lexer = agdaLexer
  parser :: LBNF -> State (BackendState 'Agda) Result
  parser = agdaParser
  parserTest :: LBNF -> State (BackendState 'Agda) Result
  parserTest = agdaParserTest
  makefile :: LBNF -> State (BackendState 'Agda) Result
  makefile = agdaMakefile
