module BNFC.Backend.Rust where

import BNFC.Interface.Backend
import BNFC.Interface.Features
import BNFC.Interface.Manifest
import BNFC.Interface.Rename as R
import BNFC.Prelude
import Options.Applicative

import BNFC.Backend.Rust.AbstractSyntax
import BNFC.Backend.Rust.InitState
import BNFC.Backend.Rust.Lexer
import BNFC.Backend.Rust.Makefile
import BNFC.Backend.Rust.Options
import BNFC.Backend.Rust.Parser
import BNFC.Backend.Rust.Printer
import BNFC.Backend.Rust.State
import BNFC.Backends.Internal (Backends (Rust))

instance Backend 'Rust where
  type BackendOptions 'Rust = RustBackendOptions
  type BackendState 'Rust = RustBackendState
  manifest =
    Manifest
      { name = "Rust"
      , commandName = "rust"
      , description = "Output Rust code for use with Logos and LALRPop"
      , kind = [Parser, Lexer]
      }
  renameLabel :: Rule
  renameLabel = R.idRule
  renameDefine :: Rule
  renameDefine = R.idRule
  renameCategory :: Rule
  renameCategory = R.idRule

  parseOpts :: Parser RustBackendOptions
  parseOpts = rustOptionsParser

  initState
    :: BackendEnv 'Rust -> Except String (BackendState 'Rust)
  initState = rustInitState
  abstractSyntax :: BackendExec 'Rust Result
  abstractSyntax = rustAbstractSyntax
  printer :: BackendExec 'Rust Result
  printer = rustPrinter
  lexer :: BackendExec 'Rust Result
  lexer = rustLexer
  parser :: BackendExec 'Rust Result
  parser = rustParser

  -- parserTest :: BackendExec 'Rust Result
  -- parserTest = undefined
  makefile :: BackendExec 'Rust Result
  makefile = rustMakefile

  features =
    supportsDuplicateNames
      <> layoutSyntaxIf (pure False) "Not supporting top-level layout syntax"
      <> positionTokensIf (pure True) "Position in bytes, unless `--full-position`"
