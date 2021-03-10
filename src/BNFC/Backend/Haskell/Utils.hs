{-# LANGUAGE OverloadedStrings #-}

module BNFC.Backend.Haskell.Utils where

import BNFC.CF
import BNFC.Prelude

import BNFC.Types.Position

import           Data.Char
import Data.List            (foldl')
import           Data.Maybe
import qualified Data.Map    as Map
import           Data.String (fromString)

import Prettyprinter

import Debug.Trace
import Text.Show.Pretty (ppShow)

-- TODO add indexes, processing of ASTRules?

parseCat :: Cat -> Doc ann
parseCat = fromString . printCatName

parseCName :: CatName -> Doc ann
parseCName = fromString . avoidReservedWords . toList

-- | Haskell's reserved words.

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

fstCharUpper :: String -> String
fstCharUpper (x:xs) =
  if (isUpper x) then x : xs else (toUpper x) : xs
fstCharUpper []     = panic "Name string is empty"

fstCharUpperDoc :: String -> Doc ann
fstCharUpperDoc = fromString . fstCharUpper

fstCharLower :: String -> String
fstCharLower (x:xs) =
  if (isLower x) then x : xs else (toLower x) : xs
fstCharLower [] = panic "Name string is empty"

charToString :: Char -> String
charToString c = [c]

-- | Make a variable name for a category.

catToVarName :: Cat -> String
catToVarName = avoidReservedWords . toVarName
  where
    toVarName :: Cat -> String
    toVarName = \case
      (Cat bc) -> case bc of
        (BuiltinCat b) -> builtinToVar b
        (IdentCat _) -> "x"
        (TokenCat name) -> toList name
        (BaseCat name) -> fstCharLower $ toList name
      (ListCat c) -> fstCharLower $ printCatName c ++ "s"
      (CoerceCat name _) -> fstCharLower $ toList name
    builtinToVar :: BuiltinCat -> String
    builtinToVar = \case
      BChar    -> "c"
      BDouble  -> "d"
      BInteger -> "n"
      BString  -> "str"

-- Turn (non-terminal) items into indexed variables.
indexVars :: [Item' String1] -> [(String, Integer)]
indexVars arhs = reverse $ removeIndexes withIndex
  where
    items :: [(Bool, String, Integer)]
    items = itemToVar <$> arhs
    withIndex = foldl' f (Map.empty, []) items
      where
        f :: (Map String Integer, [(String, Integer)])
              -> (Bool, String, Integer)
              -> (Map String Integer, [(String, Integer)])
        f b (nt, s, i) = case nt of
          True  -> ( m, (s, i) : snd b )
          False -> ( m, (s ++ occ, i) : snd b )
          where
            m = Map.alter (Just . maybe 1 (+1)) s (fst b)
            occ = show $ fromJust $ Map.lookup s m

    itemToVar :: Item' String1 -> (Bool, String, Integer)
    itemToVar (Terminal  s1)       = (True, '"' : avoidReservedWords1 s1 ++ ['"'], 0)
    itemToVar (NTerminal category) = (False, catToVarName category, getCatPrec category)

    nTerminals :: [String]
    nTerminals =  (\(_,s,_) -> s) <$> filter (\(b,_,_) -> b == False) items

    -- remove index from singletons.
    removeIndexes :: (Map String Integer, [(String, Integer)])
                     -> [(String, Integer)]
    removeIndexes (m,l) =
      if null singletons
      then l
      else foldl' removeIndex l singletons
      where
        -- singletons that are non-terminal.
        singletons = filter (`elem` nTerminals) (Map.keys $ Map.filter (== 1) m)

    removeIndex :: [(String, Integer)] -> String -> [(String, Integer)]
    removeIndex vars arg =
      (\(s,i) -> if s == (arg ++ "1") then (init s, i) else (s,i)) <$> vars
