{-# LANGUAGE QuasiQuotes #-}

module BNFC.Backend.Rust.Printer where

import BNFC.CF
import BNFC.Interface
import BNFC.Prelude
import BNFC.Utils.Text qualified as T
import Data.String.Interpolate (i)

import BNFC.Backend.Rust.Utilities.Abs
import BNFC.Backend.Rust.Utilities.Convert
import BNFC.Backend.Rust.Utilities.Lin
import BNFC.Backend.Rust.Utilities.Mod
import BNFC.Backend.Rust.Utilities.Path
import BNFC.Backend.Rust.Utilities.StaticFiles
import BNFC.Backend.Rust.Utilities.Types

rustPrinter :: RustConstraint b => BackendExec b FileOutputs
rustPrinter = do
  modReg ModPrinter
  genBy <- modGenBy ModPrinter
  lbnf <- asks envLbnf
  rInstances :: [ImplForBlock] <- liftEnvReader . convert . _lbnfASTRulesAP $ lbnf
  tInstances <- liftEnvReader . convert . _lbnfTokenDefs $ lbnf
  bInstances <- liftEnvReader . convert . _lbnfParserBuiltins $ lbnf
  instP <- linP (map (Ident "Linearize",) (concat [bInstances, tInstances, rInstances]))
  let content = T.unparagraphs [genBy, traitDef, instP]
  path <- modPath ModPrinter
  return $ [FileContents path content]

traitDef :: Text
traitDef =
  [i|
use super::abs;
use std::fmt;

pub(crate) trait Linearize {
    fn linearize(&self, prec: usize, fmt: &mut fmt::Formatter<'_>) -> fmt::Result;
    fn get_prec(&self) -> usize {0}
}
|]
