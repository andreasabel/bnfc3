{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeFamilies #-}

module BNFC.Backend.OCaml where

import BNFC.Interface
import BNFC.Prelude
import Options.Applicative

import BNFC.Backends.Internal (Backends (OCaml))

instance Backend 'OCaml where
  type BackendOptions 'OCaml = OcamlBackendOptions
  type BackendState 'OCaml = OcamlBackendState
  manifest =
    Manifest
      { name = "OCaml"
      , commandName = "ocaml"
      , description = "Output OCaml code"
      , kind = [Parser, Lexer]
      }
  parseOpts :: Parser OcamlBackendOptions
  parseOpts = undefined
  initState
    :: BackendEnv 'OCaml -> Except String (BackendState 'OCaml)
  initState = undefined
  abstractSyntax :: BackendExec 'OCaml FileOutputs
  abstractSyntax = undefined
  printer :: BackendExec 'OCaml FileOutputs
  printer = undefined
  lexer :: BackendExec 'OCaml FileOutputs
  lexer = undefined
  parser :: BackendExec 'OCaml FileOutputs
  parser = undefined
  parserTest :: BackendExec 'OCaml FileOutputs
  parserTest = undefined
  makefile :: BackendExec 'OCaml FileOutputs
  makefile = undefined

newtype OcamlBackendOptions = OcamlOpts Bool

ocamlOptionsParser :: Parser OcamlBackendOptions
ocamlOptionsParser = OcamlOpts <$> oMenhir
 where
  -- menhir option
  oMenhir =
    switch
      ( long "menhir"
          <> help "Output OCaml code for use with ocamllex and menhir"
      )

data OcamlBackendState
