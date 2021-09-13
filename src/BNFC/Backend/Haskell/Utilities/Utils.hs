{-# LANGUAGE OverloadedStrings #-}

module BNFC.Backend.Haskell.Utilities.Utils where

import BNFC.Backend.Common.StringUtils

import BNFC.Backend.Haskell.Options

import BNFC.Backend.Haskell.Utilities.ReservedWords

import BNFC.CF

import BNFC.Options

import BNFC.Prelude

import BNFC.Types.Position

import           Data.List   (intersperse, sortBy)
import qualified Data.Map as Map
import           Data.String (fromString)

import System.FilePath       ((</>), addExtension)

import Prettyprinter


-- | Generalization of 'Control.Monad.unless'.

unless :: Monoid m => Bool -> m -> m
unless False m = m
unless True  _ = mempty

-- | Generalization of 'Control.Monad.when'.

when :: Monoid m => Bool -> m -> m
when True  m = m
when False _ = mempty


------------------------------------------------------

-- | Token data type for lexer and parser specification generation.

data Token = Builtin BuiltinCat | Identifier | UserDefined CatName
  deriving Show

printTokenName :: Token -> String
printTokenName = \case
  Builtin b     -> toList $ printBuiltinCat b
  Identifier    -> "Ident"
  UserDefined s -> toList s

------------------------------------------------------

-- * Parameterization by 'TokenText'.

tokenTextImport :: TokenText -> Doc ()
tokenTextImport = \case
  StringToken     -> emptyDoc
  ByteStringToken -> fromString "import qualified Data.ByteString.Char8 as BS"
  TextToken       -> fromString "import qualified Data.Text"

tokenTextType :: TokenText -> Doc ()
tokenTextType = \case
  StringToken     -> fromString "String"
  ByteStringToken -> fromString "BS.ByteString"
  TextToken       -> fromString "Data.Text.Text"

tokenTextPack :: TokenText -> String -> String
tokenTextPack t s = case t of
  StringToken     -> fromString s
  ByteStringToken -> fromString $ "BS.pack " ++ s
  TextToken       -> fromString $ "Data.Text.pack " ++ s

tokenTextPackParens :: TokenText -> String -> Doc ()
tokenTextPackParens t s = case t of
  StringToken     -> fromString  s
  ByteStringToken -> parens $ fromString $ "BS.pack " ++ s
  TextToken       -> parens $ fromString $ "Data.Text.pack " ++ s

tokenTextUnpack :: TokenText -> String -> Doc ()
tokenTextUnpack t s = case t of
  StringToken     -> fromString s
  ByteStringToken -> parens $ fromString $ "BS.unpack " ++ s
  TextToken       -> parens $ fromString $ "Data.Text.unpack " ++ s

------------------------------------------------------

-- | Make a variable name for a category.

catToVarName :: Cat -> String
catToVarName = avoidReservedWords . toVarName
  where
    toVarName :: Cat -> String
    toVarName = \case
      (Cat bc) -> case bc of
        (BuiltinCat b)  -> builtinToVar b
        (IdentCat _)    -> "x"
        (TokenCat name) -> fstCharLower $ toList name
        (BaseCat name)  -> fstCharLower $ toList name
      (ListCat c) -> fstCharLower $ printCatName c ++ "s"
      (CoerceCat name _) -> fstCharLower $ toList name
    builtinToVar :: BuiltinCat -> String
    builtinToVar = \case
      BChar    -> "c"
      BDouble  -> "d"
      BInteger -> "n"
      BString  -> "str"

------------------------------------------------------

posType :: String
posType = "BNFC'Position"

posConstr :: String
posConstr = "BNFC'Position"

noPosConstr :: String
noPosConstr = "BNFC'NoPosition"

------------------------------------------------------

-- | Relative filepath where to write generated components.

mkOutputPath :: Bool           -- in directory option
             -> String         -- language name (.cf file name)
             -> String         -- component to generate
             -> String         -- file extension
             -> FilePath
mkOutputPath True lang component extension =
  addExtension (fstCharUpper lang </> component) extension
mkOutputPath False lang component extension =
  addExtension (component ++ fstCharUpper lang) extension

-- | Make module name of generated files.

mkModuleName :: Bool           -- in directory option
             -> String         -- language name (.cf file name)
             -> String         -- component to generate
             -> String
mkModuleName True  lang component = fstCharUpper lang ++ "." ++ component
mkModuleName False lang component = component ++ fstCharUpper lang
