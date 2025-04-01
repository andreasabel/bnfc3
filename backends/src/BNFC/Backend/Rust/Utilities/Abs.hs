module BNFC.Backend.Rust.Utilities.Abs
  ( RustAbs (..)
  , Definition (..)
  , isTypeParam
  , Visibility (..)
  , Attribute
  , Ident (..)
  , Fields (..)
  , isUnit
  , isSelf
  , isTupleStruct
  , borrow
  , borrowMut
  , arg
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
  , GenericParam (..)
  , LifeTimeParam (..)
  , TypeParam (..)
  , TypeParamBound (..)
  , LifeTime
  , ImplForBlock (..)
  , lifeTimeParamRemoveBound
  , typeParamRemoveBound
  , genericParamRemoveBound
  , lifeTimeParam
  , fieldsToList
  , typeInfo
  , absType
  ) where

import BNFC.Prelude
import Data.Set qualified as Set

data RustAbs = RustAbs
  { absEnums :: [EnumDef]
  , absFunctions :: [FunctionDef]
  , absStructs :: [StructDef]
  }

-- | A definition, which may be a Struct, Enum or Function definition
data Definition = DefStruct StructDef | DefEnum EnumDef | DefFunction FunctionDef deriving Show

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

data Visibility = Pub | PubCrate | PubSuper | Private deriving (Eq, Show)

type Attribute = Text

newtype Ident = Ident Text deriving (Eq, Ord, Show)

type LifeTime = Text

instance AsText Ident where
  asText (Ident i) = i

instance ToText Ident where
  toText (Ident i) = i

data Fields
  = FieldsNamed [(Ident, Field)]
  | FieldsUnnamed [Field]
  | FieldsUnit
  deriving (Eq, Show)

isUnit :: Fields -> Bool
isUnit FieldsUnit = True
isUnit _ = False

fieldsToList :: Fields -> Maybe [Field]
fieldsToList (FieldsUnnamed fs) = Just fs
fieldsToList (FieldsNamed fs) = Just $ snd <$> fs
fieldsToList FieldsUnit = Nothing

data Type
  = AbsType Ident
  | Exact Ident
  | Box Type
  | Vec Type
  | Borrow Type (Maybe LifeTime)
  | BorrowMut Type (Maybe LifeTime)
  | Self
  -- \| Self
  deriving (Eq, Ord, Show)

borrow :: Type -> Type
borrow = flip Borrow Nothing

borrowMut :: Type -> Type
borrowMut = flip BorrowMut Nothing

isSelf :: Type -> Bool
isSelf = \case
  Self -> True
  Borrow Self _ -> True
  BorrowMut Self _ -> True
  _ -> False

data Field = Field
  { fieldVisibility :: Visibility
  , fieldAttrs :: [Attribute]
  , fieldType :: Type
  }
  deriving (Eq, Show)

data StructDef = Struct
  { structIdent :: Ident
  , structAttrs :: [Attribute]
  , structVisibility :: Visibility
  , structFields :: Fields
  , structImpl :: ImplBlock
  , structImplFors :: [(Ident, ImplForBlock)]
  }
  deriving Show

isTupleStruct :: StructDef -> Bool
isTupleStruct (Struct {structFields = FieldsNamed _}) = False
isTupleStruct _ = True

data EnumDef = Enum
  { enumIdent :: Ident
  , enumAttrs :: [Attribute]
  , enumVisibility :: Visibility
  , enumVariants :: [EnumVariant]
  , enumImpl :: ImplBlock
  , enumImplFors :: [(Ident, ImplForBlock)]
  }
  deriving Show

data EnumVariant = Variant
  { variantAttrs :: [Attribute]
  , variantIdent :: Ident
  , variantFields :: Fields
  }
  deriving Show

data ImplBlock = ImplBlock
  { implFns :: [FunctionDef]
  }
  deriving Show

data ImplForBlock = ImplForBlock
  { implFor :: Type
  , implForQualified :: Bool
  , implForFns :: [FunctionDef]
  }
  deriving Show

data FunctionDef = FnDef
  { fnVis :: Visibility
  , fnIdent :: Ident
  , fnArgs :: [FunctionArg]
  , fnRet :: Type
  , fnBody :: [Text]
  }
  deriving Show

data GenericParam = LifeTime LifeTimeParam | Type TypeParam deriving (Eq, Ord, Show)

isTypeParam :: GenericParam -> Bool
isTypeParam Type {} = True
isTypeParam _ = False

data LifeTimeParam = LifeTimeParam
  { lifeTimeIdent :: LifeTime
  , lifeTimeBound :: [Ident]
  }
  deriving (Eq, Ord, Show)

lifeTimeParam :: LifeTime -> LifeTimeParam
lifeTimeParam l = LifeTimeParam l []

data TypeParam = TypeParam
  { typeParamIdent :: Ident
  , typeParamBound :: [TypeParamBound]
  , typeParamDefualt :: Maybe Type
  }
  deriving (Eq, Ord, Show)

data TypeParamBound = TraitBound Ident | LifeTimeBound LifeTime deriving (Eq, Ord, Show)

lifeTimeParamRemoveBound :: LifeTimeParam -> LifeTimeParam
lifeTimeParamRemoveBound (LifeTimeParam ident _) = LifeTimeParam ident []
{-# INLINE lifeTimeParamRemoveBound #-}

typeParamRemoveBound :: TypeParam -> TypeParam
typeParamRemoveBound (TypeParam ident _ _) = TypeParam ident [] Nothing
{-# INLINE typeParamRemoveBound #-}

genericParamRemoveBound :: GenericParam -> GenericParam
genericParamRemoveBound = \case
  LifeTime l -> LifeTime $ lifeTimeParamRemoveBound l
  Type t -> Type $ typeParamRemoveBound t
{-# INLINE genericParamRemoveBound #-}

data FunctionArg
  = Arg
  { argMut :: Bool
  , argIdent :: Ident
  , argType :: Type
  }
  deriving Show

arg :: Ident -> Type -> FunctionArg
arg = Arg False

-- | @absType (AbsType ident) = Just ident@
absType :: Type -> Maybe Ident
absType (AbsType ident) = Just ident
absType _ = Nothing

-- | (GenericParams used, Ident of AbsType)
typeInfo :: Type -> (Set GenericParam, Maybe Ident)
typeInfo = go Set.empty
 where
  go gs = \case
    AbsType i -> (gs, Just i)
    Vec t -> go gs t
    Box t -> go gs t
    Borrow t l -> go (maybe gs (flip Set.insert gs . LifeTime . lifeTimeParam) l) t
    BorrowMut t l -> go (maybe gs (flip Set.insert gs . LifeTime . lifeTimeParam) l) t
    Exact _ -> (gs, Nothing)
    Self -> (gs, Nothing)
