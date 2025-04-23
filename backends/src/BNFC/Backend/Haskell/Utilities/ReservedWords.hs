{-# LANGUAGE OverloadedStrings #-}

-- | Haskell's reserved words.
module BNFC.Backend.Haskell.Utilities.ReservedWords where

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

-- | Modifier to avoid clashes in definition. (Not needed anymore; fixed by rules)
avoidReservedWords :: String -> String
avoidReservedWords = id

avoidReservedWords1 :: String1 -> String1
avoidReservedWords1 = id

avoidReservedWords' :: String1 -> String
avoidReservedWords' = toList

avoidReservedWordsArgs :: String -> String
avoidReservedWordsArgs x
  | x `elem` hsReservedWords = x ++ "_"
  | otherwise = x

avoidReservedWordsArgs' :: String1 -> String
avoidReservedWordsArgs' = avoidReservedWordsArgs . toList
