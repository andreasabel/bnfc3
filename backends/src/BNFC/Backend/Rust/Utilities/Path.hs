module BNFC.Backend.Rust.Utilities.Path where

import BNFC.Interface
import BNFC.Prelude

import BNFC.Backend.Rust.Options
import BNFC.Backend.Rust.Utilities.Constraint
import BNFC.Backend.Rust.Utilities.Mod

pathSrc :: RustConstraint b => FilePath -> String -> BackendExec b FilePath
pathSrc file ext = do
  crate <- asks $ parserCrateName . envBackendOpts
  return $ crate </> "src" </> file <.> ext

pathCrate :: RustConstraint b => FilePath -> String -> BackendExec b FilePath
pathCrate file ext = do
  crate <- asks $ parserCrateName . envBackendOpts
  return $ crate </> file <.> ext

pathSrcRs :: RustConstraint b => FilePath -> BackendExec b FilePath
pathSrcRs = flip pathSrc "rs"

pathMod :: RustConstraint b => Mod -> BackendExec b FilePath
pathMod m = do
  crate <- asks $ parserCrateName . envBackendOpts
  return $ crate </> "src" </> modFileName m <.> modFileExt m
