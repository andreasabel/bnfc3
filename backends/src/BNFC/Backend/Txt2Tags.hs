{-# LANGUAGE TypeFamilies #-}

module BNFC.Backend.Txt2Tags where

import BNFC.CF
import BNFC.Interface.Backend
import BNFC.Interface.GlobalOptions
import BNFC.Interface.Manifest
import BNFC.Prelude
import Options.Applicative

import BNFC.Backend.Common.CF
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
      , invokeBy = "txt2tags"
      , description = "Output a text file to feed to txt2tags"
      , kind = [Documentation]
      }
  parseOpts :: Parser Txt2TagsBackendOptions
  parseOpts = txt2tagsOptionsParser
  initState
    :: LBNF
    -> GlobalOptions
    -> BackendOptions 'Txt2Tags
    -> Except String (BackendState 'Txt2Tags)
  initState _ globalOpts txtopts = txt2tagsInitState globalOpts txtopts
  abstractSyntax :: LBNF -> State (BackendState 'Txt2Tags) Result
  abstractSyntax = txt2tags
  printer :: LBNF -> State (BackendState 'Txt2Tags) Result
  printer _ = return []
  lexer :: LBNF -> State (BackendState 'Txt2Tags) Result
  lexer _ = return []
  parser :: LBNF -> State (BackendState 'Txt2Tags) Result
  parser _ = return []
  parserTest :: LBNF -> State (BackendState 'Txt2Tags) Result
  parserTest _ = return []
  makefile :: LBNF -> State (BackendState 'Txt2Tags) Result
  makefile = txt2tagsmakefile
