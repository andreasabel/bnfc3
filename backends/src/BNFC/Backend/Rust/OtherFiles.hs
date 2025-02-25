module BNFC.Backend.Rust.OtherFiles where

import BNFC.Interface
import BNFC.Prelude
import BNFC.Utils.Text qualified as T
import Data.Set qualified as Set
import Data.Text qualified as T

import BNFC.Backend.Rust.Options
import BNFC.Backend.Rust.State
import BNFC.Backend.Rust.Utilities.Dependency
import BNFC.Backend.Rust.Utilities.Lin
import BNFC.Backend.Rust.Utilities.Mod
import BNFC.Backend.Rust.Utilities.Path
import BNFC.Backend.Rust.Utilities.Text qualified as T
import BNFC.Backend.Rust.Utilities.Types

rustOtherFiles
  :: RustConstraint b
  => BackendExec b FileOutputs
rustOtherFiles = sequence [cargo, build, lib]

cargo :: RustConstraint b => BackendExec b FileContents
cargo = do
  mods <- gets rustMods
  crateName <- asks $ pack . parserCrateName . envBackendOpts
  ds <- lin . concatMap dependencies $ mods
  path <- pathCrate "Cargo" "toml"
  let contents =
        T.concat
          [ "[package]\n"
          , "name = "
          , T.quote crateName
          , "\nversion = "
          , T.quote "0.1.0"
          , "\nedition = "
          , T.quote "2021"
          , T.append "\n\n" <$?> ds
          ]
  return $ FileContents path contents

build :: RustConstraint b => BackendExec b FileContents
build = do
  path <- pathCrate "build" "rs"
  grammar <- asks $ pack . takeBaseName . optInput . envCompileOpts
  let print = T.concat ["println!(\"cargo::rerun-if-changed=src/", grammar, ".lalrpop\");"]
      contents = T.unlines ["fn main() {", T.indent print, T.indent "lalrpop::process_root().unwrap();", "}"]
  return $ FileContents path contents

lib :: forall b. RustConstraint b => BackendExec b FileContents
lib = do
  mods <- gets rustMods
  path <- pathSrc "lib" "rs"
  contents <- fmap T.unlines . mapM modDeclare . Set.toList $ mods
  return $ FileContents path contents
 where
  modDeclare :: RustConstraint b => Mod -> BackendExec b Text
  modDeclare = \case
    ModParser -> do
      grammar <- asks $ pack . takeBaseName . optInput . envCompileOpts
      return
        $ T.concat ["lalrpop_util::lalrpop_mod!(pub ", modFullName ModParser, ", \"/", grammar, ".rs\");"]
    mod -> return . T.encircle "pub mod " ";" . modFullName $ mod
