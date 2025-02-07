{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeFamilies #-}

module BNFC.Backend.C where

import BNFC.CF
import BNFC.Interface.Backend
import BNFC.Interface.GlobalOptions
import BNFC.Interface.Manifest
import BNFC.Prelude
import Options.Applicative

import BNFC.Backends.Internal (Backends (C))

instance Backend 'C where
  type BackendOptions 'C = CBackendOptions
  type BackendState 'C = CBackendState

  manifest =
    Manifest
      { name = "C"
      , invokeBy = "c"
      , description = "Output C code"
      , kind = [Parser, Lexer]
      }

  parseOpts :: Parser CBackendOptions
  parseOpts = undefined
  initState
    :: LBNF -> GlobalOptions -> BackendOptions 'C -> Except String (BackendState 'C)
  initState = undefined
  abstractSyntax :: LBNF -> State (BackendState 'C) Result
  abstractSyntax = undefined
  printer :: LBNF -> State (BackendState 'C) Result
  printer = undefined
  lexer :: LBNF -> State (BackendState 'C) Result
  lexer = undefined
  parser :: LBNF -> State (BackendState 'C) Result
  parser = undefined
  parserTest :: LBNF -> State (BackendState 'C) Result
  parserTest = undefined
  makefile :: LBNF -> State (BackendState 'C) Result
  makefile = undefined

newtype CBackendOptions = COpts Bool

cOptionsParser :: Parser CBackendOptions
cOptionsParser = COpts <$> oLineNumbers
 where
  -- line-numbers option
  oLineNumbers =
    switch
      ( short 'l'
          <> long "line-numbers"
          <> help "Add and set line_number field for all syntax classes"
      )

data CBackendState
