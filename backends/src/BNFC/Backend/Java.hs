{-# LANGUAGE CPP #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeFamilies #-}

module BNFC.Backend.Java where

import BNFC.Interface
import BNFC.Prelude
import Options.Applicative

import BNFC.Backend.Common.Utils (concatMakefile)
import BNFC.Backends.Internal (Backends (Java))

instance Backend 'Java where
  type BackendOptions 'Java = JavaBackendOptions
  manifest =
    Manifest
      { name = "Java"
      , commandName = "java"
      , description = "Output Java code (not implemented)"
      , kind = [Parser, Lexer]
      }
  parseOpts :: Parser JavaBackendOptions
  parseOpts = javaOptionsParser

data JavaBackendOptions = JavaOpts
  { lineNumbers :: Bool
  , nameSpace :: Maybe String
  , jlex :: Bool
  , jflex :: Bool
  , antlr4 :: Bool
  }

javaOptionsParser :: Parser JavaBackendOptions
javaOptionsParser =
  JavaOpts
    <$> oLineNumbers
    <*> oNameSpace
    <*> oJLex
    <*> oJFlex
    <*> oAntlr4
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

  -- jlex option
  oJLex =
    switch
      ( long "jlex"
          <> help "Lex with JLex, parse with CUP (default)"
      )

  -- jflex option
  oJFlex =
    switch
      ( long "jflex"
          <> help "Lex with JFlex, parse with CUP"
      )

  -- antlr4 option
  oAntlr4 =
    switch
      ( long "antlr4"
          <> help "Lex and parse with antlr4"
      )
