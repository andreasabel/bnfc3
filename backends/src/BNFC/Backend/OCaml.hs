{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeFamilies #-}

module BNFC.Backend.OCaml where

import BNFC.CF
import BNFC.Interface.Backend
import BNFC.Interface.GlobalOptions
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
      , invokeBy = "ocaml"
      , description = "Output OCaml code"
      , kind = [Parser, Lexer]
      }
  parseOpts :: Parser OcamlBackendOptions
  parseOpts = undefined
  initState
    :: LBNF -> GlobalOptions -> BackendOptions 'OCaml -> Except String (BackendState 'OCaml)
  initState = undefined
  abstractSyntax :: LBNF -> State (BackendState 'OCaml) Result
  abstractSyntax = undefined
  printer :: LBNF -> State (BackendState 'OCaml) Result
  printer = undefined
  lexer :: LBNF -> State (BackendState 'OCaml) Result
  lexer = undefined
  parser :: LBNF -> State (BackendState 'OCaml) Result
  parser = undefined
  parserTest :: LBNF -> State (BackendState 'OCaml) Result
  parserTest = undefined
  makefile :: LBNF -> State (BackendState 'OCaml) Result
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
