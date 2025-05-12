{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeFamilies #-}

module BNFC.Backend.OCaml where

import BNFC.Interface
import BNFC.Prelude
import Options.Applicative

import BNFC.Backends.Internal (Backends (OCaml))

instance Backend 'OCaml where
  type BackendOptions 'OCaml = OcamlBackendOptions
  manifest =
    Manifest
      { name = "OCaml"
      , commandName = "ocaml"
      , description = "Output OCaml code (not implemented)"
      , kind = [Parser, Lexer]
      }
  parseOpts :: Parser OcamlBackendOptions
  parseOpts = ocamlOptionsParser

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
