{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeFamilies #-}

module BNFC.Backend.Latex where

import BNFC.CF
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
    :: LBNF -> GlobalOptions -> BackendOptions 'Latex -> Except String (BackendState 'Latex)
  initState _ globalOpts _ = latexInitState globalOpts
  abstractSyntax :: LBNF -> State (BackendState 'Latex) Result
  abstractSyntax = latex
  printer :: LBNF -> State (BackendState 'Latex) Result
  printer _ = return []
  lexer :: LBNF -> State (BackendState 'Latex) Result
  lexer _ = return []
  parser :: LBNF -> State (BackendState 'Latex) Result
  parser _ = return []
  parserTest :: LBNF -> State (BackendState 'Latex) Result
  parserTest _ = return []
  makefile :: LBNF -> State (BackendState 'Latex) Result
  makefile = latexmakefile
