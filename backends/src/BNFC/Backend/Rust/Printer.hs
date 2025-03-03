{-# LANGUAGE QuasiQuotes #-}

module BNFC.Backend.Rust.Printer where

import BNFC.CF
import BNFC.Interface
import BNFC.Prelude
import BNFC.Utils.Text qualified as T
import Data.String.Interpolate (i)

import BNFC.Backend.Rust.Utilities.Abs
import BNFC.Backend.Rust.Utilities.Constraint
import BNFC.Backend.Rust.Utilities.Convert
import BNFC.Backend.Rust.Utilities.InitStateM
import BNFC.Backend.Rust.Utilities.Lin
import BNFC.Backend.Rust.Utilities.Mod
import BNFC.Backend.Rust.Utilities.Path
import BNFC.Backend.Rust.Utilities.StaticFiles

linearizeTraitName :: Text
linearizeTraitName = "Linearize"

rustPrinter :: RustConstraint b => BackendExec b FileOutputs
rustPrinter = do
  modReg ModPrinter
  genBy <- modGenBy ModPrinter
  lbnf <- asks envLbnf
  rInstances :: [ImplForBlock] <- liftInitStateM . convert . _lbnfASTRulesAP $ lbnf
  tInstances <- liftInitStateM . convert . _lbnfTokenDefs $ lbnf
  bInstances <- liftInitStateM . convert . _lbnfParserBuiltins $ lbnf
  instP <- linP (map (Ident linearizeTraitName,) (concat [bInstances, tInstances, rInstances]))
  let content = T.unparagraphs [genBy, traitDef, instP]
  path <- pathMod ModPrinter
  return $ [FileContents path content]

traitDef :: Text
traitDef =
  [i|
use super::#{modName ModAbs};
use std::fmt;

pub(crate) trait #{linearizeTraitName} {
    fn #{linearizeFnName}(&self, #{linearizeFnArgPrec}: usize, fmt: &mut fmt::Formatter<'_>) -> fmt::Result;
    fn #{getPrecFnName}(&self) -> usize {0}
}
|]
