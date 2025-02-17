module BNFC.CF.Utils where

import Data.Map qualified as Map

import BNFC.CF.CF
import BNFC.Prelude
import BNFC.Types.Position

-- * Categories

---------------------------------------------------------------------------

-- ** Distinguishing categories

---------------------------------------------------------------------------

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

-- | Is @Cat@ between used builtins?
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

-- ** Printing categories

------------------------------------------------------------------------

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
  BuiltinCat b -> toList $ printBuiltinCat b
  IdentCat i -> toList $ printIdentCat i
  TokenCat c -> toList c
  BaseCat c -> toList c
printTypeName :: Type -> String
printTypeName (BaseType b) = printBaseCatName b
printTypeName (ListType t) = printTypeName t
-- * Labels

---------------------------------------------------------------------------

-- ** Distinguishing labels

---------------------------------------------------------------------------
isDef :: Label -> Bool
isDef = \case
  LId _ -> False
  LDef _ -> True
  LWild -> False
  LNil -> False
  LCons -> False
  LSg -> False
isCoercion :: Label -> Bool
isCoercion = \case
  LId _ -> False
  LDef _ -> False
  LWild -> True
  LNil -> False
  LCons -> False
  LSg -> False
isList :: Label -> Bool
isList = \case
  LId _ -> False
  LDef _ -> False
  LWild -> False
  LNil -> True
  LCons -> True
  LSg -> True

-- | Will the @Label@ be used to print the AST ?
isALabel :: Label -> Bool
isALabel = \case
  LId _ -> True
  LDef _ -> False
  LWild -> False
  LNil -> False
  LCons -> False
  LSg -> False

-- | Will the @Label@ be used to print the pretty printer ?
isPLabel :: Label -> Bool
isPLabel = \case
  LId _ -> True
  LDef _ -> False
  LWild -> False
  LNil -> True
  LCons -> True
  LSg -> True

-- ** Printing labels

---------------------------------------------------------------------------

-- | Print @Label@ name.
printLabelName :: Label -> Maybe String
printLabelName = \case
  LId lname -> Just . toList $ lname
  LDef lname -> Just . toList $ lname
  LWild -> Nothing
  LNil -> Nothing
  LCons -> Nothing
  LSg -> Nothing

-- * RHS

---------------------------------------------------------------------------

-- ** Distinguishing items

---------------------------------------------------------------------------
isNTerminal :: Item' a -> Bool
isNTerminal (Terminal _) = False
isNTerminal (NTerminal _) = True
isItemListCat :: Item' a -> Bool
isItemListCat (Terminal _) = False
isItemListCat (NTerminal cat) = case cat of
  (Cat _) -> False
  (ListCat _) -> True
  (CoerceCat _ _) -> False
isItemBuiltin :: Item' a -> Bool
isItemBuiltin (Terminal _) = False
isItemBuiltin (NTerminal cat) = isCatBuiltin cat

-- ** Layouts.

-- This function doesn't check for layout stop since a layout stop can not
-- occur without a layout start. This is checked in the checks performed before
-- the state initialization.

-- | Does the LBNF file use layout syntax?
layoutsAreUsed :: LBNF -> Bool
layoutsAreUsed lbnf =
  isJust (_lbnfLayoutTop lbnf)
    || not (Map.null (_lbnfLayoutStart lbnf))

-- ** Tokens

---------------------------------------------------------------------------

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
