{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeFamilies #-}

module BNFC.Backend.Haskell where

import BNFC.Interface
import BNFC.Interface.Rename qualified as R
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
import BNFC.Backend.Haskell.Utilities.ReservedWords (hsReservedWords)
import BNFC.Backends.Internal (Backends (Haskell))

instance Backend 'Haskell where
  type BackendOptions 'Haskell = HaskellBackendOptions
  type BackendState 'Haskell = HaskellBackendState
  manifest =
    Manifest
      { name = "Haskell"
      , commandName = "haskell"
      , description = "Output Haskell code for use with Alex and Happy"
      , kind = [Parser, Lexer]
      }
  labelRule :: Rule
  labelRule = rule
  defineRule :: Rule
  defineRule = rule
  categoryRule :: Rule
  categoryRule = rule
  argRule :: Rule
  argRule = hsArgRule

  parseOpts :: Parser HaskellBackendOptions
  parseOpts = haskellOptionsParser
  initState
    :: BackendEnv 'Haskell -> Except String (BackendState 'Haskell)
  initState = haskellInitState
  abstractSyntax :: BackendExec 'Haskell FileOutputs
  abstractSyntax = do
    st <- get
    if gadt $ haskellOpts st
      then haskellAbstractSyntaxGADT
      else haskellAbstractSyntax
  printer :: BackendExec 'Haskell FileOutputs
  printer = haskellPrinter
  lexer :: BackendExec 'Haskell FileOutputs
  lexer = haskellLexer
  parser :: BackendExec 'Haskell FileOutputs
  parser = haskellParser
  parserTest :: BackendExec 'Haskell FileOutputs
  parserTest = haskellParserTest
  makefile :: BackendExec 'Haskell FileOutputs
  makefile = haskellmakefile

  features =
    supportsMakefile
      <> supportsLayoutSyntax
      <> supportsDuplicateNames
      <> supportsPositionTokens

rule, hsArgRule :: Rule
rule = R.modifying (R.setPattern (map pack hsReservedWords)) (R.Appending "'")
hsArgRule = R.modifying (R.setPattern (map pack hsReservedWords)) (R.Appending "_")
