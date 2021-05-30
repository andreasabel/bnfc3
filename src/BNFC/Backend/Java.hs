{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE DataKinds #-}

module BNFC.Backend.Java where

import BNFC.CF
import BNFC.Prelude hiding (option)

import BNFC.Options

import BNFC.Types.Position

import BNFC.Backend.CommonInterface.Backend

import Control.Monad.State

import Control.Applicative ((<*>))

import Options.Applicative

instance Backend 'TargetJava where
  type BackendOptions 'TargetJava = JavaBackendOptions
  type BackendState 'TargetJava = JavaBackendState
  parseOpts :: Parser JavaBackendOptions
  parseOpts = undefined
  initState  :: SharedOptions -> BackendOptions 'TargetJava -> BackendState 'TargetJava
  initState = undefined
  lexer :: LBNF -> State (BackendState 'TargetJava) Result
  lexer = undefined
  parser :: LBNF -> State (BackendState 'TargetJava) Result
  parser = undefined
  abstractSyntax :: LBNF -> State (BackendState 'TargetJava) Result
  abstractSyntax = undefined
  printer :: LBNF -> State (BackendState 'TargetJava) Result
  printer = undefined
  makefile :: State (BackendState 'TargetJava) Result
  makefile = undefined

data JavaBackendOptions

data JavaBackendState
