module BNFC.CF.Utils where

import Data.Map qualified as Map

import BNFC.CF.Types
import BNFC.Prelude
import BNFC.Types.Position
import BNFC.Utils.List1 qualified as List1

-- * Categories

-- | Convert 'Cat' to 'Type', converting 'CoerceCat' to 'BaseCat'.
catToType :: Cat -> Type
catToType = \case
  Cat c -> BaseType c
  ListCat c -> ListType $ catToType c
  CoerceCat x _ -> BaseType $ BaseCat x

-- | Convert 'Cat' to an identifier, prefixing List categories with "List" and
-- suffixing coerced categories with the number.
catToIdentifier :: Cat -> String1
catToIdentifier = \case
  Cat x -> baseCatToIdentifier x
  CoerceCat x n -> List1.appendList x $ show n
  ListCat c -> "List" <> catToIdentifier c

-- | Get @Cat@ coercion number, returns 0 if @Cat@ is not coerced.
getCatPrec :: Cat -> Integer
getCatPrec = \case
  (Cat _) -> 0
  (ListCat c) -> getCatPrec c
  (CoerceCat _ i) -> i

-- ** Conversion to identifiers

-- | Converts a 'BaseCat' to an identifier (the standard BNFC names).
baseCatToIdentifier :: BaseCat -> String1
baseCatToIdentifier = \case
  BuiltinCat b -> builtinCatToIdentifier b
  IdentCat i -> identCatToIdentifier i
  TokenCat x -> x
  BaseCat x -> x

-- ** Builtin categories

-- | All builtin cats and their identifiers (their normal BNFC names).
builtinCats :: [(BuiltinCat, String1)]
builtinCats = map (\b -> (b, builtinCatToIdentifier b)) allItems

-- | Converts a 'BuiltinCat' to an identifier (the standard BNFC names).
builtinCatToIdentifier :: BuiltinCat -> String1
builtinCatToIdentifier = \case
  BChar -> "Char"
  BDouble -> "Double"
  BInteger -> "Integer"
  BString -> "String"

identCatToIdentifier :: IdentCat -> String1
identCatToIdentifier BIdent = "Ident"

-- ** Distinguishing categories

-- | Is @Cat@ coerced?
isCatCoerced :: Cat -> Bool
isCatCoerced = \case
  (Cat _) -> False
  (ListCat _) -> False
  (CoerceCat _ _) -> True

-- | Is @Cat@ list category?
isCatList :: Cat -> Bool
isCatList = \case
  (Cat _) -> False
  (ListCat _) -> True
  (CoerceCat _ _) -> False

-- | Is @Cat@ a @BuiltinCat@ (of any dimension)?
isCatBuiltin :: Cat -> Bool
isCatBuiltin = \case
  (Cat bcat) -> case bcat of
    BuiltinCat _ -> True
    IdentCat _ -> False
    TokenCat _ -> False
    BaseCat _ -> False
  (ListCat c) -> isCatBuiltin c
  (CoerceCat _ _) -> False

-- | Is a @BaseCat@ a builtin category?
isBuiltin :: BaseCat -> Bool
isBuiltin = \case
  BuiltinCat _ -> True
  IdentCat _ -> False
  TokenCat _ -> False
  BaseCat _ -> False

-- | Is a @BaseCat@ an identifier?
isIdentifier :: BaseCat -> Bool
isIdentifier = \case
  BuiltinCat _ -> False
  IdentCat _ -> True
  TokenCat _ -> False
  BaseCat _ -> False

-- | Is a @BaseCat@ a token category?
isToken :: BaseCat -> Bool
isToken = \case
  BuiltinCat _ -> False
  IdentCat _ -> False
  TokenCat _ -> True
  BaseCat _ -> False

-- ** Printing categories (todo: maybe this is more appropriate to have close to backends?)

-- | Print @CatName@ from @Cat@ in AST generator.
printCatName :: Cat -> String
printCatName = \case
  Cat b -> printBaseCatName b
  ListCat c -> printCatName c
  CoerceCat c _ -> toList c

printCatNamePrec :: Cat -> String
printCatNamePrec = \case
  Cat b -> printBaseCatName b
  ListCat c -> printCatNamePrec c
  CoerceCat c i -> toList c ++ show i
printCatNamePrec' :: Cat -> String
printCatNamePrec' = \case
  Cat b -> printBaseCatName b
  ListCat c -> "List" ++ printCatNamePrec' c
  CoerceCat c i -> toList c ++ show i
printBaseCatName :: BaseCat -> String
printBaseCatName = \case
  BuiltinCat b -> toList $ builtinCatToIdentifier b
  IdentCat i -> toList $ identCatToIdentifier i
  TokenCat c -> toList c
  BaseCat c -> toList c
printTypeName :: Type -> String
printTypeName (BaseType b) = printBaseCatName b
printTypeName (ListType t) = printTypeName t

-- * Labels

-- ** Distinguishing labels

isDef :: Label -> Bool
isDef = \case
  LId _ -> False
  LDef _ -> True
  LWild -> False
  LNil -> False
  LCons -> False
  LSnoc -> False
  LSg -> False
isCoercion :: Label -> Bool
isCoercion = \case
  LId _ -> False
  LDef _ -> False
  LWild -> True
  LNil -> False
  LCons -> False
  LSnoc -> False
  LSg -> False
isList :: Label -> Bool
isList = \case
  LId _ -> False
  LDef _ -> False
  LWild -> False
  LNil -> True
  LCons -> True
  LSnoc -> True
  LSg -> True

-- | Will the @Label@ be used to print the AST ?
isALabel :: Label -> Bool
isALabel = \case
  LId _ -> True
  LDef _ -> False
  LWild -> False
  LNil -> False
  LCons -> False
  LSnoc -> False
  LSg -> False

-- | Will the @Label@ be used to print the pretty printer ?
isPLabel :: Label -> Bool
isPLabel = \case
  LId _ -> True
  LDef _ -> False
  LWild -> False
  LNil -> True
  LCons -> True
  LSnoc -> True
  LSg -> True

-- ** Label names

-- | Gets the @Label@ name used in the grammar, that is, the identifier label or the define label.
-- If the label is a wildcard, or any list operation, this returns Nothing.
getLabelName :: Label -> Maybe String
getLabelName = \case
  LId lname -> Just . toList $ lname
  LDef lname -> Just . toList $ lname
  LWild -> Nothing
  LNil -> Nothing
  LCons -> Nothing
  LSnoc -> Nothing
  LSg -> Nothing

-- * RHS

-- ** Distinguishing items

-- | Is @Item'@ a @NTerminal@?
isNTerminal :: Item' a -> Bool
isNTerminal (Terminal _) = False
isNTerminal (NTerminal _) = True

-- | Is @Item'@ a @ListCat@?
isItemListCat :: Item' a -> Bool
isItemListCat (Terminal _) = False
isItemListCat (NTerminal cat) = case cat of
  (Cat _) -> False
  (ListCat _) -> True
  (CoerceCat _ _) -> False

-- | Is @Item'@ a @BuiltinCat@ (of any dimension)?
isItemBuiltin :: Item' a -> Bool
isItemBuiltin (Terminal _) = False
isItemBuiltin (NTerminal cat) = isCatBuiltin cat

-- ** Extracting

-- | Get the non-terminals of a rhs in left-to-right order.
rhsCats :: RHS' a -> [Cat]
rhsCats = mapMaybe $ \case
  Terminal {} -> Nothing
  NTerminal c -> Just c

-- | Get the types of a rhs.
rhsType :: RHS' a -> [Type]
rhsType = map catToType . rhsCats

-- * Tokens

-- | Is the (with-position) token a non-positional token?
isNoPositionToken :: WithPosition TokenDef -> Bool
isNoPositionToken def = positionToken (wpThing def) == NoPositionToken

-- | Does the LBNF grammar contain any non-positional tokens?
hasNoPositionToken :: LBNF -> Bool
hasNoPositionToken = any isNoPositionToken . Map.elems . _lbnfTokenDefs

-- | Is the (with-position) token a positional token?
isPositionToken :: WithPosition TokenDef -> Bool
isPositionToken def = positionToken (wpThing def) == PositionToken

-- | Does the LBNF grammar contain any positional tokens?
hasPositionToken :: LBNF -> Bool
hasPositionToken = any isPositionToken . Map.elems . _lbnfTokenDefs

-- | Is the token a positional token?
isPosToken :: TokenDef -> Bool
isPosToken def = positionToken def == PositionToken

-- * Misc. grammar utilities

-- | Does the LBNF file use layout syntax?

-- Impl note: This function doesn't check for layout stop since a layout stop can not
-- occur without a layout start. This is checked in the checks performed before
-- the state initialization.
layoutsAreUsed :: LBNF -> Bool
layoutsAreUsed lbnf =
  isJust (_lbnfLayoutTop lbnf)
    || not (Map.null (_lbnfLayoutStart lbnf))
