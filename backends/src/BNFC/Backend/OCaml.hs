{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeFamilies #-}

module BNFC.Backend.OCaml where

import BNFC.Interface.Backend
import BNFC.Interface.Manifest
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
  abstractSyntax :: BackendExec 'OCaml Result
  abstractSyntax = undefined
  printer :: BackendExec 'OCaml Result
  printer = undefined
  lexer :: BackendExec 'OCaml Result
  lexer = undefined
  parser :: BackendExec 'OCaml Result
  parser = undefined
  parserTest :: BackendExec 'OCaml Result
  parserTest = undefined
  makefile :: BackendExec 'OCaml Result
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
