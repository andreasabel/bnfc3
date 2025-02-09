{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeFamilies #-}

module BNFC.Backend.Latex where

import BNFC.Interface.Backend
import BNFC.Interface.GlobalOptions
import BNFC.Interface.Manifest
import BNFC.Prelude
import Options.Applicative

import BNFC.Backend.Latex.Latex
import BNFC.Backend.Latex.Makefile
import BNFC.Backends.Internal (Backends (Latex))

instance Backend 'Latex where
  type BackendOptions 'Latex = ()
  type BackendState 'Latex = ()
  parseOpts :: Parser ()
  parseOpts = pure ()
  manifest =
    Manifest
      { name = "LaTeX"
      , invokeBy = "latex"
      , description = "Output LaTeX code to generate a PDF description of the language"
      , kind = [Documentation]
      }
  initState :: BackendEnv 'Latex -> Except String (BackendState 'Latex)
  initState _ = pure ()
  abstractSyntax :: BackendExec 'Latex Result
  abstractSyntax = do
    lbnf <- asks envLbnf
    opts <- asks envGlobalOpts
    let cfName = takeBaseName $ optInput $ opts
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
    opts <- asks envGlobalOpts
    let cfName = takeBaseName $ optInput $ opts
    return [("Makefile", makefileString cfName)]
