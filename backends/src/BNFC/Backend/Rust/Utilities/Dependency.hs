module BNFC.Backend.Rust.Utilities.Dependency where

import BNFC.Interface
import BNFC.Prelude
import Data.Set qualified as Set

import BNFC.Backend.Rust.Options (RustBackendOptions (noFlatAst))
import BNFC.Backend.Rust.Utilities.Constraint
import BNFC.Backend.Rust.Utilities.Mod

type DependencyName = Text

type DependencyVersion = Text

type CrateFeature = Text

data DependencyType = Normal | Build deriving (Eq, Ord, Show)

isNormal :: Dependency -> Bool
isNormal (Dependency Normal _ _ _) = True
isNormal _ = False

data Dependency
  = Dependency DependencyType DependencyName DependencyVersion [CrateFeature]
  deriving (Eq, Ord, Show)

bumpalo :: Dependency
bumpalo = Dependency Normal "bumpalo" "3.17.0" []

logos :: Dependency
logos = Dependency Normal "logos" "0.15.0" []

lalrpop :: Dependency
lalrpop = Dependency Build "lalrpop" "0.22.1" []

lalrpopUtil :: Dependency
lalrpopUtil = Dependency Normal "lalrpop-util" "0.22.1" []

thiserror :: Dependency
thiserror = Dependency Normal "thiserror" "1.0.30" []

dependencies :: RustConstraint b => Mod -> BackendExec b (Set Dependency)
dependencies m = do
  isFlat <- asks $ not . noFlatAst . envBackendOpts
  return $ case m of
    ModLexer -> insertIf isFlat bumpalo $ Set.fromList [logos, thiserror]
    ModParser ->
      insertIf isFlat bumpalo $ Set.fromList [lalrpop, lalrpopUtil]
    ModAbs -> Set.empty
    ModVariants -> Set.empty
    ModPrinter -> Set.empty
    ModMain -> Set.empty

allDependencies :: RustConstraint b => Set Mod -> BackendExec b (Set Dependency)
allDependencies = fmap Set.unions . mapM dependencies . Set.toList
