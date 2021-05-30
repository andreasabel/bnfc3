{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE DataKinds #-}

module BNFC.Backend.CPP where

import BNFC.CF
import BNFC.Prelude hiding (option)

import BNFC.Options

import BNFC.Types.Position

import BNFC.Backend.CommonInterface.Backend

import Control.Monad.State

import Control.Applicative ((<*>))

import Options.Applicative

instance Backend 'TargetCpp where
  type BackendOptions 'TargetCpp = CPPBackendOptions
  type BackendState 'TargetCpp = CPPBackendState
  parseOpts :: Parser CPPBackendOptions
  parseOpts = undefined
  initState  :: SharedOptions -> BackendOptions 'TargetCpp -> BackendState 'TargetCpp
  initState = undefined
  lexer :: LBNF -> State (BackendState 'TargetCpp) Result
  lexer = undefined
  parser :: LBNF -> State (BackendState 'TargetCpp) Result
  parser = undefined
  abstractSyntax :: LBNF -> State (BackendState 'TargetCpp) Result
  abstractSyntax = undefined
  printer :: LBNF -> State (BackendState 'TargetCpp) Result
  printer = undefined
  makefile :: State (BackendState 'TargetCpp) Result
  makefile = undefined

data CPPBackendOptions

data CPPBackendState
