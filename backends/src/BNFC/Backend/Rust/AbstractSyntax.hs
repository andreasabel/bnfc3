{-# LANGUAGE QuasiQuotes #-}

module BNFC.Backend.Rust.AbstractSyntax where

import BNFC.Interface
import BNFC.Prelude hiding (enclose)
import BNFC.Utils.Text qualified as T
import Data.Text qualified as T

import BNFC.Backend.Rust.State
import BNFC.Backend.Rust.Utilities.Abs
import BNFC.Backend.Rust.Utilities.Lin
import BNFC.Backend.Rust.Utilities.Mod
import BNFC.Backend.Rust.Utilities.Path
import BNFC.Backend.Rust.Utilities.StaticFiles
import BNFC.Backend.Rust.Utilities.Text qualified as T
import BNFC.Backend.Rust.Utilities.Types

rustAbstractSyntax :: RustConstraint b => BackendExec b FileOutputs
rustAbstractSyntax = do
  modReg ModAbs
  genBy <- modGenBy ModAbs
  defs <- definitions
  variants <- variantsMod
  let contents =
        T.unparagraphs
          [ genBy
          , "#![allow(non_snake_case, unused_mut)]"
          , "use super::printer::Linearize;"
          , variants
          , defs
          ]
  path <- modPath ModAbs
  return [FileContents path contents]

definitions :: RustConstraint b => BackendExec b Text
definitions =
  T.unparagraphs
    <$> traverse
      (gets rustAbs >>=)
      [linP . absStructs, linP . absEnums, linP . absFunctions]

variantsMod :: RustConstraint b => BackendExec b Text
variantsMod =
  gets
    $ T.encircle "pub mod variants {\n" "}"
    . T.unlines
    <$> fmap (T.encircle (T.indent "pub use super::") "::*;" . toText . enumIdent)
    . absEnums
    . rustAbs
