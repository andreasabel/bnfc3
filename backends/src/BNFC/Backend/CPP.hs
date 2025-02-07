{-# LANGUAGE CPP #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeFamilies #-}

module BNFC.Backend.CPP where

import BNFC.CF
import BNFC.Interface.Backend
import BNFC.Interface.GlobalOptions
import BNFC.Interface.Manifest
import BNFC.Prelude
import Options.Applicative

import BNFC.Backends.Internal (Backends (Cpp))

instance Backend 'Cpp where
  type BackendOptions 'Cpp = CppBackendOptions
  type BackendState 'Cpp = CppBackendState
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
    :: LBNF -> GlobalOptions -> BackendOptions 'Cpp -> Except String (BackendState 'Cpp)
  initState = undefined
  abstractSyntax :: LBNF -> State (BackendState 'Cpp) Result
  abstractSyntax = undefined
  printer :: LBNF -> State (BackendState 'Cpp) Result
  printer = undefined
  lexer :: LBNF -> State (BackendState 'Cpp) Result
  lexer = undefined
  parser :: LBNF -> State (BackendState 'Cpp) Result
  parser = undefined
  parserTest :: LBNF -> State (BackendState 'Cpp) Result
  parserTest = undefined
  makefile :: LBNF -> State (BackendState 'Cpp) Result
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
    optional
      $ strOption
        ( short 'p'
            <> long "name-space"
            <> help "Prepend NAMESPACE to the package/module name"
            <> metavar "NAMESPACE"
        )

data CppBackendState
