{-# LANGUAGE TypeFamilies #-}

module BNFC.Backend.Txt2Tags where

import BNFC.Interface
import BNFC.Prelude
import Options.Applicative

import BNFC.Backend.Common.Utils (concatMakefile)
import BNFC.Backend.Txt2Tags.Makefile
import BNFC.Backend.Txt2Tags.Options
import BNFC.Backend.Txt2Tags.Txt2Tags
import BNFC.Backends.Internal (Backends (Txt2Tags))

instance Backend 'Txt2Tags where
  type BackendOptions 'Txt2Tags = Txt2TagsBackendOptions
  manifest =
    Manifest
      { name = "Txt2Tags"
      , commandName = "txt2tags"
      , description = "Output a text file to feed to txt2tags"
      , kind = [Documentation]
      }

  parseOpts :: Parser Txt2TagsBackendOptions
  parseOpts = txt2tagsOptionsParser

  runBackend :: BackendExec 'Txt2Tags FileOutputs
  runBackend = concatMakefile txt2tagsmakefile [txt2tags]

  features =
    supportsDuplicateNames
      <> supportsLayoutSyntax
      <> supportsMakefile
      <> supportsPositionTokens
      <> supportsRegexMinus
