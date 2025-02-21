module BNFC.Backend.Rust.Utilities.Mod where

import BNFC.Interface
import BNFC.Prelude
import BNFC.Utils.Text qualified as T
import Data.Text qualified as T

import BNFC.Backend.Rust.Options
import BNFC.Backend.Rust.Utilities.Types

data Mod = ModLexer | ModParser | ModAbs | ModVariants deriving Eq

class File a where
  path :: a -> FilePath

instance Show Mod where
  show = unpack . toText

instance ToText Mod where
  toText = \case
    ModLexer -> "lexer"
    ModParser -> "parser"
    ModAbs -> "abs"
    ModVariants -> "abs::variants"

instance File Mod where
  path = \case
    ModLexer -> "lexer"
    ModParser -> "parser"
    ModAbs -> "abs"
    ModVariants -> "abs"

modPath :: RustConstraint b => Mod -> BackendExec b FilePath
modPath mod = do
  crate <- asks $ parserCrateName . envBackendOpts
  return $ crate </> "src" </> show mod <.> "rs"

modImport :: Mod -> Text
modImport = T.encircle "use " ";" . toText

modImports :: [Mod] -> Text
modImports = T.unlines . fmap modImport
