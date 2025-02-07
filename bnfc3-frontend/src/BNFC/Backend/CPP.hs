{-# LANGUAGE CPP #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeFamilies #-}

module BNFC.Backend.CPP where

import Options.Applicative

import BNFC.CF
import BNFC.Interface.Backend
import BNFC.Interface.GlobalOptions
import BNFC.Interface.Manifest
import BNFC.Options.Target
import BNFC.Prelude

instance Backend 'TargetCpp where
  type BackendOptions 'TargetCpp = CppBackendOptions
  type BackendState 'TargetCpp = CppBackendState
  manifest =
    Manifest
      { name = "C++"
      , invokeBy = "cpp"
      , description = "Output C++ code"
      , kind = [Parser, Lexer]
      }
  parseOpts :: Parser CppBackendOptions
  parseOpts = undefined
  initState
    :: LBNF -> GlobalOptions -> BackendOptions 'TargetCpp -> Except String (BackendState 'TargetCpp)
  initState = undefined
  abstractSyntax :: LBNF -> State (BackendState 'TargetCpp) Result
  abstractSyntax = undefined
  printer :: LBNF -> State (BackendState 'TargetCpp) Result
  printer = undefined
  lexer :: LBNF -> State (BackendState 'TargetCpp) Result
  lexer = undefined
  parser :: LBNF -> State (BackendState 'TargetCpp) Result
  parser = undefined
  parserTest :: LBNF -> State (BackendState 'TargetCpp) Result
  parserTest = undefined
  makefile :: LBNF -> State (BackendState 'TargetCpp) Result
  makefile = undefined

data CppBackendOptions = CppOpts
  { lineNumbers :: Bool
  , nameSpace :: Maybe String
  }

cppOptionsParser :: Parser CppBackendOptions
cppOptionsParser = CppOpts <$> oLineNumbers <*> oNameSpace
 where
  -- line-numbers option
  oLineNumbers =
    switch
      ( short 'l'
          <> long "line-numbers"
          <> help "Add and set line_number field for all syntax classes"
      )

  -- name-space option
  oNameSpace =
    optional $
      strOption
        ( short 'p'
            <> long "name-space"
            <> help "Prepend NAMESPACE to the package/module name"
            <> metavar "NAMESPACE"
        )

data CppBackendState
