module BNFC.Backend.Rust.Utilities.Dependency where

import BNFC.Prelude

import BNFC.Backend.Rust.Utilities.Mod (Mod (..))

type DependencyName = Text

type DependencyVersion = Text

type Feature = Text

data DependencyType = Normal | Build deriving (Eq, Ord, Show)

isNormal :: Dependency -> Bool
isNormal (Dependency Normal _ _ _) = True
isNormal _ = False

data Dependency
  = Dependency DependencyType DependencyName DependencyVersion [Feature]
  deriving (Eq, Ord, Show)

dependencies :: Mod -> [Dependency]
dependencies = \case
  ModLexer -> [Dependency Normal "logos" "0.15.0" [], Dependency Normal "thiserror" "1.0.30" []]
  ModParser -> [Dependency Normal "lalrpop-util" "0.22.1" [], Dependency Build "lalrpop" "0.22.1" []]
  ModAbs -> []
  ModVariants -> []
  ModPrinter -> []
