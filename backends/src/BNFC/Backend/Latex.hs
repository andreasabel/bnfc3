{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeFamilies #-}

module BNFC.Backend.Latex where

import BNFC.Interface
import BNFC.Prelude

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
  abstractSyntax :: BackendExec 'Latex FileOutputs
  abstractSyntax = do
    lbnf <- asks envLbnf
    opts <- asks envCompileOpts
    let cfName = takeBaseName $ optInput opts
    return [FileContents (cfName <.> "tex") (pack $ cf2string lbnf cfName)]
  printer :: BackendExec 'Latex FileOutputs
  printer = return []
  lexer :: BackendExec 'Latex FileOutputs
  lexer = return []
  parser :: BackendExec 'Latex FileOutputs
  parser = return []
  parserTest :: BackendExec 'Latex FileOutputs
  parserTest = return []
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
