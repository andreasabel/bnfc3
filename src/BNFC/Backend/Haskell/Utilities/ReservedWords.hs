{-# LANGUAGE OverloadedStrings #-}

-- | Haskell's reserved words.

module BNFC.Backend.Haskell.Utilities.ReservedWords where

import BNFC.CF

import BNFC.Prelude

hsReservedWords :: [String]
hsReservedWords =
  [ "as"
  , "case"
  , "class"
  , "data"
  , "default"
  , "deriving"
  , "do"
  , "else"
  , "family"
  , "forall"
  , "foreign"
  , "hiding"
  , "if"
  , "import"
  , "in"
  , "infix"
  , "infixl"
  , "infixr"
  , "instance"
  , "let"
  , "mdo"
  , "module"
  , "newtype"
  , "of"
  , "pattern"
  , "proc"
  , "qualified"
  , "rec"
  , "then"
  , "type"
  , "where"
  ]

-- | Modifier to avoid clashes in definition.

avoidReservedWords :: String -> String
avoidReservedWords  x
  | x `elem` hsReservedWords = x ++ "'"
  | otherwise                = x

avoidReservedWords1 :: String1 -> String
avoidReservedWords1 = avoidReservedWords . toList

{- TODO maybe remove
avoidReservedWords' :: Type -> Type
avoidReservedWords' t
  | printTypeName t `elem` hsReservedWords = case t of
    c@(BaseType b) -> case b of
      (BuiltinCat _) -> c -- Ident is not a reserved word.
      (IdentCat _)  -> c -- Builtins are not reserved words.
      (TokenCat cn) -> BaseType (TokenCat (cn <> "'" ))
      (BaseCat  cn) -> BaseType (BaseCat (cn <> "'" ))
    (ListType lt) -> ListType $ avoidReservedWords' lt
  | otherwise = t
-}
