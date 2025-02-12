{-# LANGUAGE CPP #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeFamilies #-}

module BNFC.Backend.CPP where

import BNFC.Interface.Backend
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
      , commandName = "cpp"
      , description = "Output C++ code"
      , kind = [Parser, Lexer]
      }
  parseOpts :: Parser CppBackendOptions
  parseOpts = undefined
  initState
    :: BackendEnv 'Cpp -> Except String (BackendState 'Cpp)
  initState = undefined
  abstractSyntax :: BackendExec 'Cpp Result
  abstractSyntax = undefined
  printer :: BackendExec 'Cpp Result
  printer = undefined
  lexer :: BackendExec 'Cpp Result
  lexer = undefined
  parser :: BackendExec 'Cpp Result
  parser = undefined
  parserTest :: BackendExec 'Cpp Result
  parserTest = undefined
  makefile :: BackendExec 'Cpp Result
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
