module BNFC.Backend.Haskell.CF where

-- import BNFC.Utils.List1 qualified as List1

import BNFC.CF
import BNFC.Prelude
import BNFC.Types.Position
import Data.Map qualified as Map

import BNFC.Backend.Common.StringUtils (escapeChars)

-- * Types

---------------------------------------------------------------------------
isListType :: Type -> Bool
isListType (BaseType _) = False
isListType (ListType _) = True
isBuiltinType :: Type -> Bool
isBuiltinType (BaseType b) = isBuiltin b
isBuiltinType (ListType t) = isBuiltinType t
isIdentType :: Type -> Bool
isIdentType (BaseType b) = isIdentifier b
isIdentType (ListType t) = isIdentType t
isTokenType :: Type -> Bool
isTokenType (BaseType b) = isToken b
isTokenType (ListType t) = isTokenType t

-- printTypeName :: Type -> String
-- printTypeName (BaseType b) = printBaseCatName b
-- printTypeName (ListType t) = printTypeName t

-- * Token definitions

------------------------------------------------------------------------
hasIdentifier :: TokenDefs -> Bool
hasIdentifier defs =
  length
    (filter (== True) (isIdent . wpThing <$> Map.elems defs))
    == 1
-- * Labels

---------------------------------------------------------------------------
-- Print parser rule name.
printRuleName :: Label -> String
printRuleName = \case
  LId lname -> toList lname
  LDef lname -> toList lname
  LWild -> "_"
  LNil -> "[]"
  LCons -> "(:)"
  LSnoc -> "(flip (flip (++) . (:[])))"
  LSg -> "(:[])"
-- * RHS

---------------------------------------------------------------------------

-- | Print names of @Cat@ in a rhs.
printRhsCats :: [Item' a] -> [String]
printRhsCats = mapMaybe printItemCat
 where
  printItemCat :: Item' a -> Maybe String
  printItemCat (Terminal _) = Nothing
  printItemCat (NTerminal cat) = Just $ printCatName cat

-- | Get @Cat@s in a rhs.
getRhsCats :: [Item' a] -> [Cat]
getRhsCats = mapMaybe getItemCat
 where
  getItemCat :: Item' a -> Maybe Cat
  getItemCat (Terminal _) = Nothing
  getItemCat (NTerminal cat) = Just cat

printItemName :: Item' String1 -> String
printItemName (Terminal s1) = '"' : (escapeChars . toList) s1 ++ ['"']
printItemName (NTerminal cat) = printCatNamePrec cat
-- * Functions

---------------------------------------------------------------------------

-- | Print @Exp@ (function body in define pragma).
printExp :: Bool -> String -> Exp -> String
printExp functor functorParam exp =
  if functor
    then printExp2 functorParam exp
    else printExp1 exp

printExp1 :: Exp -> String
printExp1 = \case
  (App label _fType exps) ->
    fromJust (getLabelName label)
      ++ concatMap
        ( \e ->
            if isApp1 e
              then " (" ++ printExp1 e ++ ")"
              else ((" " ++) . printExp1) e
        )
        exps
  (Var p) -> toList $ paramName p
  (LitInteger i) -> show i
  (LitDouble d) -> show d
  (LitChar c) -> "\"" ++ show c ++ "\""
  (LitString s) -> "\"" ++ s ++ "\""
printExp2 :: String -> Exp -> String
printExp2 functorParam = \case
  (App label fType exps) ->
    if isTokenType $ targetType fType
      then fromJust $ getLabelName label
      else
        fromJust (getLabelName label)
          ++ " "
          ++ functorParam
          ++ concatMap
            ( \e ->
                if isApp2 e
                  then " (" ++ printExp2 functorParam e ++ ")"
                  else ((" " ++) . printExp2 functorParam) e
            )
            exps
  (Var p) -> toList $ paramName p
  (LitInteger i) -> show i
  (LitDouble d) -> show d
  (LitChar c) -> "\"" ++ show c ++ "\""
  (LitString s) -> "\"" ++ s ++ "\""

-- Is @Exp@ an application containing a non emtpy list of expressions.
isApp1 :: Exp -> Bool
isApp1 = \case
  App _ _ exps -> not $ null exps
  Var _ -> False
  LitInteger _ -> False
  LitDouble _ -> False
  LitChar _ -> False
  LitString _ -> False

-- Is @Exp@ an application.
isApp2 :: Exp -> Bool
isApp2 = \case
  App _ _ _ -> True
  Var _ -> False
  LitInteger _ -> False
  LitDouble _ -> False
  LitChar _ -> False
  LitString _ -> False
