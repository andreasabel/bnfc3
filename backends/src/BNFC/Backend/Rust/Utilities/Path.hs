module BNFC.Backend.Rust.Utilities.Path where

import BNFC.Interface
import BNFC.Prelude

import BNFC.Backend.Rust.Options
import BNFC.Backend.Rust.Utilities.Mod
import BNFC.Backend.Rust.Utilities.Types

modFile :: Mod -> FilePath
modFile = \case
  ModLexer -> "lexer"
  ModParser -> "grammar.lalrpop"
  ModAbs -> "abs"
  ModVariants -> "abs"

pathSrc :: RustConstraint b => FilePath -> String -> BackendExec b FilePath
pathSrc file ext = do
  crate <- asks $ parserCrateName . envBackendOpts
  return $ crate </> "src" </> file <.> ext

pathCrate :: RustConstraint b => FilePath -> String -> BackendExec b FilePath
pathCrate file ext = do
  crate <- asks $ parserCrateName . envBackendOpts
  return $ crate </> file <.> ext

filePathRust :: RustConstraint b => FilePath -> BackendExec b FilePath
filePathRust = flip pathSrc "rs"

modPath :: RustConstraint b => Mod -> BackendExec b FilePath
modPath mod = do
  crate <- asks $ parserCrateName . envBackendOpts
  return $ crate </> "src" </> modFileName mod <.> modFileExt mod
