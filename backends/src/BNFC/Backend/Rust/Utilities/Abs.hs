module BNFC.Backend.Rust.Utilities.Abs
  ( RustAbs (..)
  , Definition (..)
  , Visibility (..)
  , Attribute
  , Ident (..)
  , Fields (..)
  , isUnit
  , isTupleStruct
  , Type (..)
  , Field (..)
  , StructDef (..)
  , EnumDef (..)
  , EnumVariant (..)
  , FunctionDef (..)
  , FunctionArg (..)
  , ImplBlock (..)
  , defEnum
  , defStruct
  , defFunction
  , allDefs
  ) where

import BNFC.Prelude

data RustAbs = RustAbs
  { -- absDefinitions :: [Definition]
    -- absStructs :: [StructDef]
    absEnums :: [EnumDef]
  , absFunctions :: [FunctionDef]
  , absStructs :: [StructDef]
  , absImpls :: [ImplBlock]
  -- absEnumVariants :: Map Ident Ident
  }

-- enumVariantFullPath :: Ident -> Abs -> Text
-- enumVariantFullPath ident abs = T.concat ["::crate::", toText . fromJust . Map.lookup ident . absEnumVariants $ abs, "::", toText ident]

-- | A definition, which may be a Struct, Enum or Function definition
data Definition = DefStruct StructDef | DefEnum EnumDef | DefFunction FunctionDef

-- | Gets a list of all definitions from a 'RustAbs'
allDefs :: RustAbs -> [Definition]
allDefs RustAbs {absEnums, absFunctions, absStructs} =
  map DefStruct absStructs ++ map DefEnum absEnums ++ map DefFunction absFunctions

defStruct :: Definition -> Maybe StructDef
defStruct (DefStruct struct) = Just struct
defStruct _ = Nothing

defEnum :: Definition -> Maybe EnumDef
defEnum (DefEnum enum) = Just enum
defEnum _ = Nothing

defFunction :: Definition -> Maybe FunctionDef
defFunction (DefFunction func) = Just func
defFunction _ = Nothing

data Visibility = Pub | PubCrate | PubSuper | Private deriving Eq

type Attribute = Text

newtype Ident = Ident Text deriving Eq

instance AsText Ident where
  asText (Ident i) = i

instance ToText Ident where
  toText (Ident i) = i

data Fields
  = FieldsNamed [(Ident, Field)]
  | FieldsUnnamed [Field]
  | FieldsUnit
  deriving Eq

isUnit :: Fields -> Bool
isUnit FieldsUnit = True
isUnit _ = False

data Type
  = Primitive Ident
  | Compound Ident
  | Box Type
  | Vec Type
  -- \| Self
  deriving Eq

-- \| Function [Type] Type

data Field = Field
  { fieldVisibility :: Visibility
  , fieldAttrs :: [Attribute]
  , fieldType :: Type
  }
  deriving Eq

data StructDef = Struct
  { structIdent :: Ident
  , structAttrs :: [Attribute]
  , structVisibility :: Visibility
  , structFields :: Fields
  }

isTupleStruct :: StructDef -> Bool
isTupleStruct (Struct {structFields = FieldsNamed _}) = False
isTupleStruct _ = True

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

data ImplBlock = ImplBlock
  { implIdent :: Ident
  , implFns :: [FunctionDef]
  }

data FunctionDef = FnDef
  { fnIdent :: Ident
  , fnArgs :: [FunctionArg]
  , fnRet :: Type
  , fnBody :: Text
  , fnVis :: Visibility
  }

data FunctionArg = Arg
  { argIdent :: Ident
  , argType :: Type
  }
