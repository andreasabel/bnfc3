{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeFamilies #-}

module BNFC.Backend.Haskell where

import BNFC.Interface.Backend
import BNFC.Interface.Features
import BNFC.Interface.Manifest
import BNFC.Interface.Rename as R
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
      , commandName = "haskell"
      , description = "Output Haskell code for use with Alex and Happy"
      , kind = [Parser, Lexer]
      }
  renameLabel :: Rule
  renameLabel = R.idRule
  renameDefine :: Rule
  renameDefine = R.idRule
  renameCategory :: Rule
  renameCategory = R.modifying R.Always (R.Prepending "Cat")
  parseOpts :: Parser HaskellBackendOptions
  parseOpts = haskellOptionsParser
  initState
    :: BackendEnv 'Haskell -> Except String (BackendState 'Haskell)
  initState = haskellInitState
  abstractSyntax :: BackendExec 'Haskell Result
  abstractSyntax = do
    st <- get
    if gadt $ haskellOpts st
      then haskellAbstractSyntaxGADT
      else haskellAbstractSyntax
  printer :: BackendExec 'Haskell Result
  printer = haskellPrinter
  lexer :: BackendExec 'Haskell Result
  lexer = haskellLexer
  parser :: BackendExec 'Haskell Result
  parser = haskellParser
  parserTest :: BackendExec 'Haskell Result
  parserTest = haskellParserTest
  makefile :: BackendExec 'Haskell Result
  makefile = haskellmakefile

  features =
    supportsMakefile
      <> supportsLayoutSyntax
      <> supportsDuplicateNames
      <> supportsPositionTokens
