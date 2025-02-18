{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeFamilies #-}

module BNFC.Backend.C where

import BNFC.Interface
import BNFC.Prelude
import Options.Applicative

import BNFC.Backends.Internal (Backends (C))

instance Backend 'C where
  type BackendOptions 'C = CBackendOptions
  type BackendState 'C = CBackendState

  manifest =
    Manifest
      { name = "C"
      , commandName = "c"
      , description = "Output C code"
      , kind = [Parser, Lexer]
      }

  parseOpts :: Parser CBackendOptions
  parseOpts = undefined
  initState
    :: BackendEnv 'C -> Except String (BackendState 'C)
  initState = undefined
  abstractSyntax :: BackendExec 'C FileOutputs
  abstractSyntax = undefined
  printer :: BackendExec 'C FileOutputs
  printer = undefined
  lexer :: BackendExec 'C FileOutputs
  lexer = undefined
  parser :: BackendExec 'C FileOutputs
  parser = undefined
  parserTest :: BackendExec 'C FileOutputs
  parserTest = undefined
  makefile :: BackendExec 'C FileOutputs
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
