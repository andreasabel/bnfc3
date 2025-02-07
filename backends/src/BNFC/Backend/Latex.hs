{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeFamilies #-}

module BNFC.Backend.Latex where

import BNFC.Interface.Backend
import BNFC.Interface.GlobalOptions
import BNFC.Interface.Manifest
import BNFC.Prelude
import Options.Applicative

import BNFC.Backend.Latex.InitState
import BNFC.Backend.Latex.Latex
import BNFC.Backend.Latex.Makefile
import BNFC.Backend.Latex.State
import BNFC.Backends.Internal (Backends (Latex))

data LatexBackendOptions = LatexOpts

latexOptionsParser :: Parser LatexBackendOptions
latexOptionsParser = pure LatexOpts

instance Backend 'Latex where
  type BackendOptions 'Latex = LatexBackendOptions
  type BackendState 'Latex = LatexBackendState
  parseOpts :: Parser LatexBackendOptions
  parseOpts = latexOptionsParser
  manifest =
    Manifest
      { name = "LaTeX"
      , invokeBy = "latex"
      , description = "Output LaTeX code to generate a PDF description of the language"
      , kind = [Documentation]
      }
  initState
    :: BackendEnv 'Latex -> Except String (BackendState 'Latex)
  initState = latexInitState . envGlobalOpts
  abstractSyntax :: BackendExec 'Latex Result
  abstractSyntax = do
    lbnf <- asks envLbnf
    st <- get
    let cfName = takeBaseName $ optInput $ globalOpt st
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
    st <- get
    let cfName = takeBaseName $ optInput $ globalOpt st
    return [("Makefile", makefileString cfName)]
