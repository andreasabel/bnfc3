module BNFC.Backend.Rust.Utilities.Arena where

import BNFC.Prelude
import Data.Set qualified as Set
import Data.Text qualified as T

import BNFC.Backend.Rust.Utilities.Abs

arenaImport :: Text
arenaImport = "use bumpalo;"

arenaLifeTime :: LifeTime
arenaLifeTime = "'a"

arenaGenerics :: Set GenericParam
arenaGenerics = Set.singleton . LifeTime $ LifeTimeParam arenaLifeTime []

arenaArgName :: Ident
arenaArgName = Ident "arena"

arenaArgType :: Type
arenaArgType = Borrow (Exact $ Ident "bumpalo::Bump") $ Just arenaLifeTime

arenaArg :: FunctionArg
arenaArg = arg arenaArgName arenaArgType

arenaAllocCall :: Text -> Text
arenaAllocCall arg = T.concat [toText arenaArgName, ".alloc(", arg, ")"]
