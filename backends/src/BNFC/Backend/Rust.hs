module BNFC.Backend.Rust where

import BNFC.Interface
import BNFC.Interface.Rename as R
import BNFC.Prelude
import Options.Applicative

import BNFC.Backend.Rust.AbstractSyntax
import BNFC.Backend.Rust.InitState
import BNFC.Backend.Rust.Lexer
import BNFC.Backend.Rust.Makefile
import BNFC.Backend.Rust.Options
import BNFC.Backend.Rust.OtherFiles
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
  labelRule :: Rule
  labelRule = upperRule
  defineRule :: Rule
  defineRule = lowerRule
  categoryRule :: Rule
  categoryRule = upperRule
  argRule :: Rule
  argRule = lowerRule

  parseOpts :: Parser RustBackendOptions
  parseOpts = rustOptionsParser

  initState
    :: BackendEnv 'Rust -> Except String (BackendState 'Rust)
  initState = rustInitState
  abstractSyntax :: BackendExec 'Rust FileOutputs
  abstractSyntax = rustAbstractSyntax
  printer :: BackendExec 'Rust FileOutputs
  printer = rustPrinter
  lexer :: BackendExec 'Rust FileOutputs
  lexer = rustLexer
  parser :: BackendExec 'Rust FileOutputs
  parser = rustParser
  otherFiles :: BackendExec 'Rust FileOutputs
  otherFiles = rustOtherFiles

  -- parserTest :: BackendExec 'Rust FileOutputs
  -- parserTest = undefined
  makefile :: BackendExec 'Rust FileOutputs
  makefile = rustMakefile

  features =
    supportsDuplicateNames
      <> layoutSyntaxIf (pure False) "Not supporting top-level layout syntax"
      <> positionTokensIf (pure True) "Position in bytes, unless `--full-position`"

upperRule :: Rule
upperRule = R.rejecting upperForbidden

lowerRule :: Rule
lowerRule = R.Sequence (R.rejecting lowerForbidden) (R.modifying lowerKeywords (R.Prepending "r#"))

-- | Uppercase identifiers forbidden in Rust (which cannot be raw identifiers)
upperForbidden :: R.Pattern
upperForbidden = R.setPattern ["Self"]

-- | Lowercase identifiers forbidden in Rust (which cannot be raw identifiers)
lowerForbidden :: R.Pattern
lowerForbidden = R.setPattern ["crate", "self", "super"]

-- | Lowercase identifiers which are reserved but allowed as raw identifiers
lowerKeywords :: R.Pattern
lowerKeywords =
  R.setPattern
    [ "as"
    , "break"
    , "const"
    , "continue"
    , "else"
    , "enum"
    , "extern"
    , "false"
    , "fn"
    , "for"
    , "if"
    , "impl"
    , "in"
    , "let"
    , "loop"
    , "match"
    , "mod"
    , "move"
    , "mut"
    , "pub"
    , "ref"
    , "return"
    , "static"
    , "struct"
    , "trait"
    , "true"
    , "type"
    , "unsafe"
    , "use"
    , "where"
    , "while"
    , "async"
    , "await"
    , "dyn"
    , "abstract"
    , "become"
    , "box"
    , "do"
    , "final"
    , "macro"
    , "override"
    , "priv"
    , "typeof"
    , "unsized"
    , "virtual"
    , "yield"
    , "try"
    , "gen"
    ]
