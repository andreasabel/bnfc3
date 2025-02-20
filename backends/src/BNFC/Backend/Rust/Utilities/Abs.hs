module BNFC.Backend.Rust.Utilities.Abs
  ( RustAbs (..)
  , Definition (..)
  , Visibility (..)
  , Attribute
  , Ident (..)
  , Fields (..)
  , Type (..)
  , Field (..)
  , StructDef (..)
  , EnumDef (..)
  , EnumVariant (..)
  , FunctionDef (..)
  , FunctionArg (..)
  ) where

import BNFC.Interface
import BNFC.Prelude
import BNFC.Utils.Text qualified as T
import Data.Map qualified as Map

import BNFC.Backend.Rust.Utilities.Constraint

data RustAbs = RustAbs
  { absDefinitions :: [Definition]
  -- absStructs :: [StructDef]
  -- absEnums :: [EnumDef]
  -- absFunctions :: [FunctionDef]
  -- absEnumVariants :: Map Ident Ident
  }

-- enumVariantFullPath :: Ident -> Abs -> Text
-- enumVariantFullPath ident abs = T.concat ["::crate::", toText . fromJust . Map.lookup ident . absEnumVariants $ abs, "::", toText ident]

data Definition = DefStruct StructDef | DefEnum EnumDef | DefFunction FunctionDef

data Visibility = Pub | PubCrate | PubSuper | Private

type Attribute = Text

newtype Ident = Ident Text

instance ToText Ident where
  toText (Ident i) = i

data Fields
  = FieldsNamed [(Ident, Field)]
  | FieldsUnnamed [Field]
  | FieldsUnit

data Type
  = Primitive Ident
  | Compound Ident
  | Box Type
  | Vec Type

-- \| Function [Type] Type

data Field = Field
  { fieldVisibility :: Visibility
  , fieldAttrs :: [Attribute]
  , fieldType :: Type
  }

data StructDef = Struct
  { structIdent :: Ident
  , structAttrs :: [Attribute]
  , structVisibility :: Visibility
  , structFields :: Fields
  }

data EnumDef = Enum
  { enumIdent :: Ident
  , enumAttrs :: [Attribute]
  , enumVisibility :: Visibility
  , enumVariants :: [EnumVariant]
  }

data EnumVariant = Variant
  { variantAttrs :: [Attribute]
  , variantIdent :: Ident
  , variantFields :: Fields
  }

data FunctionDef = FnDef
  { fnIdent :: Ident
  , fnArgs :: [FunctionArg]
  , fnRet :: Type
  , fnBody :: Text
  }

data FunctionArg = Arg
  { argIdent :: Ident
  , argType :: Type
  }
