{-# LANGUAGE QuasiQuotes #-}

module BNFC.Backend.Rust.Utilities.StaticFiles where

import BNFC.Interface
import BNFC.Prelude
import Data.String.Interpolate (__i)
import Data.Text (Text)

import BNFC.Backend.Rust.Options
import BNFC.Backend.Rust.Utilities.Mod
import BNFC.Backend.Rust.Utilities.Types

parserCargoTomlFile :: RustConstraint b => BackendExec b FileContents
parserCargoTomlFile = do
  crateName <- asks envBackendOpts <&> parserCrateName
  parserCargoToml <&> FileContents (crateName </> "Cargo.toml")

parserCargoToml :: RustConstraint b => BackendExec b Text
parserCargoToml = do
  crateName <- asks envBackendOpts <&> parserCrateName
  return
    [__i|
[package]
name = "#{crateName}"
version = "0.1.0"
edition = "2021"

[dependencies]
lalrpop-util = "0.22.1"
logos = "0.15.0"

[build-dependencies]
lalrpop = "0.22.1"
|]

parserLibFile :: RustConstraint b => BackendExec b FileContents
parserLibFile = do
  crateName <- asks envBackendOpts <&> parserCrateName
  return $ FileContents (crateName </> "src" </> "lib.rs") parserLib

parserLib :: Text
parserLib =
  [__i|
pub mod #{path ModLexer};
pub mod #{path ModParser};
pub mod #{path ModAbs};
|]
