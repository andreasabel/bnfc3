{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE DataKinds #-}

module BNFC.Backend.C where

import BNFC.CF
import BNFC.Prelude hiding (option)

import BNFC.Options

import BNFC.Types.Position

import BNFC.Backend.CommonInterface.Backend

import Control.Monad.State

import Control.Applicative ((<*>))

import Options.Applicative

instance Backend 'TargetC where
  type BackendOptions 'TargetC = CBackendOptions
  type BackendState 'TargetC = CBackendState
  parseOpts :: Parser CBackendOptions
  parseOpts = undefined
  initState  :: SharedOptions -> BackendOptions 'TargetC -> BackendState 'TargetC
  initState = undefined
  lexer :: LBNF -> State (BackendState 'TargetC) Result
  lexer = undefined
  parser :: LBNF -> State (BackendState 'TargetC) Result
  parser = undefined
  abstractSyntax :: LBNF -> State (BackendState 'TargetC) Result
  abstractSyntax = undefined
  printer :: LBNF -> State (BackendState 'TargetC) Result
  printer = undefined
  makefile :: State (BackendState 'TargetC) Result
  makefile = undefined

data CBackendOptions

data CBackendState
