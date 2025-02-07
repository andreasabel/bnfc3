module BNFC.Interface.OOAbstractSyntax where

import Data.Map qualified as Map

-- import BNFC.Backend.Common.CF
import BNFC.CF
import BNFC.Prelude
import BNFC.Types.Position

-- data structured used to generated abstract syntax
data Abs = Abs
  { posTokens :: [String] -- position token types
  , noPosTokens :: [String] -- user non-position token types
  -- listTypes   :: [(String,Bool)],        -- list types used, whether of classes
  , catClasses :: [String] -- grammar-def cats, normalized names
  , labelClasses :: [String] -- constructors, except list ones
  , signatures :: Signature -- rules for each class, incl. pos tokens
  , defineds :: Functions -- defined (non-)constructors
  }

lbnf2abs :: LBNF -> Abs
lbnf2abs lbnf =
  Abs
    { posTokens = posToks
    , noPosTokens = noposToks
    , -- , listTypes   = undefined
      catClasses = catc -- also contains list categories
    , labelClasses = labelc
    , signatures = sig
    , defineds = def
    }
 where
  astRules = _lbnfASTRules lbnf
  tokens = _lbnfTokenDefs lbnf
  posToks = toList <$> Map.keys (Map.filter isPositionToken tokens)
  noposToks = toList <$> Map.keys (Map.filter (not . isPositionToken) tokens)
  catc = printCatName <$> Map.keys astRules
  labelc = printLabelName <$> concatMap Map.keys (Map.elems astRules)
  sig = _lbnfSignature lbnf
  def = _lbnfFunctions lbnf

-- all those names that denote classes in C++
allClasses :: LBNF -> [String]
allClasses lbnf = catClasses ++ labelClasses ++ tokenClasses
 where
  astRules = _lbnfASTRules lbnf
  tokens = _lbnfTokenDefs lbnf
  -- classes coming from grammar categories
  catClasses :: [String]
  catClasses = printCatName <$> Map.keys astRules
  -- classes coming from grammar labels
  labelClasses :: [String]
  labelClasses = printLabelName <$> concatMap Map.keys (Map.elems astRules)
  -- classes coming from grammar tokens
  tokenClasses :: [String]
  tokenClasses = toList <$> Map.keys (Map.filter isPositionToken tokens)

-- all those names that denote non-class types in C++
allNonClasses :: LBNF -> [String]
allNonClasses lbnf = map fst basetypes ++ nonPosTokens
 where
  tokens = _lbnfTokenDefs lbnf
  nonPosTokens = toList <$> Map.keys (Map.filter (not . isPositionToken) tokens)

basetypes :: [([Char], [Char])]
basetypes =
  [ ("Integer", "int")
  , ("Char", "char")
  , ("Double", "double")
  , ("String", "std::string")
  , ("Ident", "std::string")
  ]

classVar :: String -> String
classVar c = map toLower c ++ "_"

pointerIf :: Bool -> String -> String
pointerIf b v = if b then "*" ++ v else v

-- Copied from Backend/Common/CF.hs. This file will eventually be removed
-- module BNFC.Backend.Common.CF where

-- * Categories

---------------------------------------------------------------------------

-- ** Distinguishing categories

---------------------------------------------------------------------------

-- | is @Cat@ coerced?
isCatCoerced :: Cat -> Bool
isCatCoerced = \case
  (Cat _) -> False
  (ListCat _) -> False
  (CoerceCat _ _) -> True

-- | is @Cat@ list category?
isCatList :: Cat -> Bool
isCatList = \case
  (Cat _) -> False
  (ListCat _) -> True
  (CoerceCat _ _) -> False

-- | is @Cat@ between used builtins.
isCatBuiltin :: Cat -> Bool
isCatBuiltin = \case
  (Cat bcat) -> case bcat of
    BuiltinCat _ -> True
    IdentCat _ -> False
    TokenCat _ -> False
    BaseCat _ -> False
  (ListCat c) -> isCatBuiltin c
  (CoerceCat _ _) -> False

-- Is a @BaseCat@ a builtin category.
isBuiltin :: BaseCat -> Bool
isBuiltin = \case
  BuiltinCat _ -> True
  IdentCat _ -> False
  TokenCat _ -> False
  BaseCat _ -> False

-- Is a @BaseCat@ an identifier.
isIdentifier :: BaseCat -> Bool
isIdentifier = \case
  BuiltinCat _ -> False
  IdentCat _ -> True
  TokenCat _ -> False
  BaseCat _ -> False

-- Is a @BaseCat@ a token category.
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

-- Will the @Label@ be used to print the AST ?
isALabel :: Label -> Bool
isALabel = \case
  LId _ -> True
  LDef _ -> False
  LWild -> False
  LNil -> False
  LCons -> False
  LSg -> False

-- Will the @Label@ be used to print the pretty printer ?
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
printLabelName :: Label -> String
printLabelName = \case
  LId lname -> toList lname
  LDef lname -> toList lname
  LWild -> panicName
  LNil -> panicName
  LCons -> panicName
  LSg -> panicName
 where
  panicName = panic "trying to print name from label with no name"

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
-- ** Token definitions

---------------------------------------------------------------------------

-- | does a token definition contain a no position token.
isNoPositionToken :: WithPosition TokenDef -> Bool
isNoPositionToken def = positionToken (wpThing def) == NoPositionToken

-- | does a token definition contain (with position) a position token.
isPositionToken :: WithPosition TokenDef -> Bool
isPositionToken def = positionToken (wpThing def) == PositionToken

-- | does a token definition contain a position token.
isPosToken :: TokenDef -> Bool
isPosToken def = positionToken def == PositionToken
