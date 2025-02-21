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
import BNFC.Backend.Rust.Utilities.Types

rustAbstractSyntax :: RustConstraint b => BackendExec b FileOutputs
rustAbstractSyntax = do
  genBy <- modGenBy ModAbs
  defs <- definitions
  variants <- variantsMod
  let contents = T.unparagraphs [genBy, variants, defs]
  path <- modPath ModAbs
  return [FileContents path contents]

definitions :: RustConstraint b => BackendExec b Text
definitions = do
  abs <- gets rustAbs
  T.unparagraphs <$> mapM ($ abs) [lin . absStructs, lin . absEnums, lin . absFunctions]

variantsMod :: RustConstraint b => BackendExec b Text
variantsMod = do
  mods <- gets $ fmap ((T.encircle "  pub use super::" ";") . toText . enumIdent) . absEnums . rustAbs -- <&> mapMaybe defEnum
  return $ T.concat ["pub mod variants {\n", T.unlines mods, "}\n\nuse variants::*;"]
