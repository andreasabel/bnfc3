{-# LANGUAGE OverloadedStrings #-}

-- | Haskell's reserved words.
module BNFC.Backend.Haskell.Utilities.ReservedWords where

import BNFC.Interface.Rename as R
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

rule, argRule :: Rule
rule = R.modifying (R.setPattern (map pack hsReservedWords)) (R.Appending "'")
argRule = R.modifying (R.setPattern (map pack hsReservedWords)) (R.Appending "_")

avoidReservedWordsArgs :: String -> String
avoidReservedWordsArgs [] = []
avoidReservedWordsArgs (x : xs) = fromJust $ R.applyRule' argRule (x :| xs) <&> toList

avoidReservedWordsArgs' :: String1 -> String
avoidReservedWordsArgs' = avoidReservedWordsArgs . toList
