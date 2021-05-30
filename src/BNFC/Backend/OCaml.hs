{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE DataKinds #-}

module BNFC.Backend.OCaml where

import BNFC.CF
import BNFC.Prelude hiding (option)

import BNFC.Options

import BNFC.Types.Position

import BNFC.Backend.CommonInterface.Backend

import Control.Monad.State

import Control.Applicative ((<*>))

import Options.Applicative

import Options.Applicative

instance Backend 'TargetOCaml where
  type BackendOptions 'TargetOCaml = OcamlBackendOptions
  type BackendState 'TargetOCaml = OcamlBackendState
  parseOpts :: Parser OcamlBackendOptions
  parseOpts = undefined
  initState  :: SharedOptions -> BackendOptions 'TargetOCaml -> BackendState 'TargetOCaml
  initState = undefined
  lexer :: LBNF -> State (BackendState 'TargetOCaml) Result
  lexer = undefined
  parser :: LBNF -> State (BackendState 'TargetOCaml) Result
  parser = undefined
  abstractSyntax :: LBNF -> State (BackendState 'TargetOCaml) Result
  abstractSyntax = undefined
  printer :: LBNF -> State (BackendState 'TargetOCaml) Result
  printer = undefined
  makefile :: State (BackendState 'TargetOCaml) Result
  makefile = undefined

data OcamlBackendOptions

data OcamlBackendState
