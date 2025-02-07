{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeFamilies #-}

module BNFC.Backend.C where

import Options.Applicative

import BNFC.CF
import BNFC.Interface.Backend
import BNFC.Interface.GlobalOptions
import BNFC.Interface.Manifest
import BNFC.Options.Target
import BNFC.Prelude

instance Backend 'TargetC where
  type BackendOptions 'TargetC = CBackendOptions
  type BackendState 'TargetC = CBackendState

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
    :: LBNF -> GlobalOptions -> BackendOptions 'TargetC -> Except String (BackendState 'TargetC)
  initState = undefined
  abstractSyntax :: LBNF -> State (BackendState 'TargetC) Result
  abstractSyntax = undefined
  printer :: LBNF -> State (BackendState 'TargetC) Result
  printer = undefined
  lexer :: LBNF -> State (BackendState 'TargetC) Result
  lexer = undefined
  parser :: LBNF -> State (BackendState 'TargetC) Result
  parser = undefined
  parserTest :: LBNF -> State (BackendState 'TargetC) Result
  parserTest = undefined
  makefile :: LBNF -> State (BackendState 'TargetC) Result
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
