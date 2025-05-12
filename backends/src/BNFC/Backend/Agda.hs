{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeFamilies #-}

module BNFC.Backend.Agda where

import BNFC.Interface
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
import BNFC.Backend.Haskell.Utilities.ReservedWords qualified as R
import BNFC.Backends.Internal (Backends (Agda))

instance Backend 'Agda where
  type BackendOptions 'Agda = AgdaBackendOptions
  type BackendState 'Agda = AgdaBackendState
  parseOpts :: Parser AgdaBackendOptions
  parseOpts = agdaOptionsParser

  categoryRule = R.rule
  labelRule = R.rule
  defineRule = R.rule
  argRule = R.argRule

  manifest =
    Manifest
      { name = "Agda"
      , commandName = "agda"
      , description =
          "Output Haskell code for use with Alex and Happy together with Agda bindings for AST, parser and printer"
      , kind = [Parser, Lexer]
      }
  initState
    :: BackendEnv 'Agda -> Except String (BackendState 'Agda)
  initState = agdaInitState
  abstractSyntax :: BackendExec 'Agda FileOutputs
  abstractSyntax = agdaAbstractSyntax
  printer :: BackendExec 'Agda FileOutputs
  printer = agdaPrinter
  lexer :: BackendExec 'Agda FileOutputs
  lexer = agdaLexer
  parser :: BackendExec 'Agda FileOutputs
  parser = agdaParser
  parserTest :: BackendExec 'Agda FileOutputs
  parserTest = agdaParserTest
  makefile :: BackendExec 'Agda FileOutputs
  makefile = agdaMakefile
  features =
    supportsDuplicateNames
      <> supportsLayoutSyntax
      <> supportsPositionTokens
      <> supportsMakefile
