{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeFamilies #-}

module BNFC.Backend.Latex where

import BNFC.Interface
import BNFC.Prelude

import BNFC.Backend.Common.Utils (concatMakefile)
import BNFC.Backend.Latex.Latex
import BNFC.Backend.Latex.Makefile
import BNFC.Backends.Internal (Backends (Latex))

instance Backend 'Latex where
  manifest =
    Manifest
      { name = "LaTeX"
      , commandName = "latex"
      , description = "Output LaTeX code to generate a PDF description of the language"
      , kind = [Documentation]
      }

  runBackend :: BackendExec 'Latex FileOutputs
  runBackend = concatMakefile makefile [gen]
   where
    gen :: BackendExec 'Latex FileOutputs
    gen = do
      lbnf <- asks envLbnf
      opts <- asks envCompileOpts
      let cfName = takeBaseName $ optInput opts
      return [FileContents (cfName <.> "tex") (pack $ cf2string lbnf cfName)]
    makefile :: BackendExec 'Latex FileOutputs
    makefile = do
      opts <- asks envCompileOpts
      let cfName = takeBaseName $ optInput $ opts
      return [FileContents "Makefile" (pack $ makefileString cfName)]

  features =
    supportsDuplicateNames
      <> supportsLayoutSyntax
      <> supportsMakefile
      <> supportsPositionTokens
      <> supportsRegexMinus
