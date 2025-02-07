{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeFamilies #-}

module BNFC.Backend.OCaml where

import Options.Applicative

import BNFC.CF
import BNFC.Interface.Backend
import BNFC.Interface.GlobalOptions
import BNFC.Interface.Manifest
import BNFC.Options.Target
import BNFC.Prelude

instance Backend 'TargetOCaml where
  type BackendOptions 'TargetOCaml = OcamlBackendOptions
  type BackendState 'TargetOCaml = OcamlBackendState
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
    :: LBNF -> GlobalOptions -> BackendOptions 'TargetOCaml -> Except String (BackendState 'TargetOCaml)
  initState = undefined
  abstractSyntax :: LBNF -> State (BackendState 'TargetOCaml) Result
  abstractSyntax = undefined
  printer :: LBNF -> State (BackendState 'TargetOCaml) Result
  printer = undefined
  lexer :: LBNF -> State (BackendState 'TargetOCaml) Result
  lexer = undefined
  parser :: LBNF -> State (BackendState 'TargetOCaml) Result
  parser = undefined
  parserTest :: LBNF -> State (BackendState 'TargetOCaml) Result
  parserTest = undefined
  makefile :: LBNF -> State (BackendState 'TargetOCaml) Result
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
