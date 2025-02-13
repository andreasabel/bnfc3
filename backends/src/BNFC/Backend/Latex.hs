{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeFamilies #-}

module BNFC.Backend.Latex where

import BNFC.Interface.Backend
import BNFC.Interface.CompileOptions
import BNFC.Interface.Features
import BNFC.Interface.Manifest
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
  abstractSyntax :: BackendExec 'Latex Result
  abstractSyntax = do
    lbnf <- asks envLbnf
    opts <- asks envCompileOpts
    let cfName = takeBaseName $ optInput opts
    return [(cfName <.> "tex", cf2string lbnf cfName)]
  printer :: BackendExec 'Latex Result
  printer = return []
  lexer :: BackendExec 'Latex Result
  lexer = return []
  parser :: BackendExec 'Latex Result
  parser = return []
  parserTest :: BackendExec 'Latex Result
  parserTest = return []
  makefile :: BackendExec 'Latex Result
  makefile = do
    opts <- asks envCompileOpts
    let cfName = takeBaseName $ optInput $ opts
    return [("Makefile", makefileString cfName)]
  features =
    supportsDuplicateNames
      <> supportsLayoutSyntax
      <> supportsMakefile
      <> supportsPositionTokens
      <> supportsRegexMinus
