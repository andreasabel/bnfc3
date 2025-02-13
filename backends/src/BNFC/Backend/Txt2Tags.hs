{-# LANGUAGE TypeFamilies #-}

module BNFC.Backend.Txt2Tags where

import BNFC.Interface.Backend
import BNFC.Interface.Features
import BNFC.Interface.Manifest
import BNFC.Prelude
import Options.Applicative

import BNFC.Backend.Txt2Tags.InitState
import BNFC.Backend.Txt2Tags.Makefile
import BNFC.Backend.Txt2Tags.Options
import BNFC.Backend.Txt2Tags.State
import BNFC.Backend.Txt2Tags.Txt2Tags
import BNFC.Backends.Internal (Backends (Txt2Tags))

instance Backend 'Txt2Tags where
  type BackendOptions 'Txt2Tags = Txt2TagsBackendOptions
  type BackendState 'Txt2Tags = Txt2TagsBackendState
  manifest =
    Manifest
      { name = "Txt2Tags"
      , commandName = "txt2tags"
      , description = "Output a text file to feed to txt2tags"
      , kind = [Documentation]
      }
  parseOpts :: Parser Txt2TagsBackendOptions
  parseOpts = txt2tagsOptionsParser
  initState
    :: BackendEnv 'Txt2Tags -> Except String (BackendState 'Txt2Tags)
  initState = txt2tagsInitState
  abstractSyntax :: BackendExec 'Txt2Tags Result
  abstractSyntax = txt2tags
  printer :: BackendExec 'Txt2Tags Result
  printer = return []
  lexer :: BackendExec 'Txt2Tags Result
  lexer = return []
  parser :: BackendExec 'Txt2Tags Result
  parser = return []
  parserTest :: BackendExec 'Txt2Tags Result
  parserTest = return []
  makefile :: BackendExec 'Txt2Tags Result
  makefile = txt2tagsmakefile
  features =
    supportsDuplicateNames
      <> supportsLayoutSyntax
      <> supportsMakefile
      <> supportsPositionTokens
      <> supportsRegexMinus
