{-# LANGUAGE QuasiQuotes #-}

module BNFC.Backend.Rust.Utilities.Regex where

import BNFC.Prelude
import BNFC.Types.Regex
import BNFC.Utils.List2 qualified as L2
import Data.String.Interpolate (i)

regexToText :: Regex -> Text
regexToText = pack . regexToString

-- | Converts a Regex to the inner part of a Rust string
regexToString :: Regex -> String
regexToString = regexToString' False

-- | Converts a part of a Regex to the inner part of a Rust string. The first argument
-- indicates whether the regex is inside a sequence (and alternations thus needs to be escaped).

-- Impl note:
-- There are two cases where we need parenthesis in Regex:
-- 1. When we have an alternation within a sequence (sequence binds tighter than alternation)
-- 2. When we have a sequence or alternation before a quantifier
--
-- (1) is ensured by the parameter insideSeq
-- (2) is ensured by parMult
regexToString' :: Bool -> Regex -> String
regexToString' insideSeq = \case
  RChar cl -> charClassToString cl
  RAlts regexes ->
    parIf insideSeq
      . concat
      . L2.toList
      $ L2.intersperse
        "|"
        (fmap regexToString regexes)
  RMinus _ _ -> error "RMinus not supported"
  REps -> ""
  RSeqs seqs -> concatMap (regexToString' True) seqs
  -- Internal note for RStar, RPlus, ROpt: We do need to parenthesize alternations, as usual, if
  -- we are @insideSeq@, however parMult accounts for that already.
  RStar r -> parMult r <> "*"
  RPlus r -> parMult r <> "+"
  ROpt r -> parMult r <> "?"

-- | Wraps a string in parenthesis
par :: String -> String
par s = [i|(#{s})|]

-- | Converts a Regex to a string, wrapping it in parenthesis if the regex is a sequence or
-- alternation (to be able to use quanifiers)
parMult :: Regex -> String
parMult r@(RSeqs _) = par $ regexToString r
parMult r@(RAlts _) = par $ regexToString r
parMult r = regexToString r

-- | Wraps a String in parenthesis if the given Bool is True
parIf :: Bool -> String -> String
parIf True = par
parIf False = id

-- | A non-accepting regex (which shouldn't exist, and always errors)
nonAcceptingRegex :: String
nonAcceptingRegex = error "Non-accepting regex" -- could be [x--x]

-- | Converts a char class to a (standalone) Regex string, errors on
-- non-representable char classes
charClassToString :: CharClass -> String
charClassToString (CMinus CAny CAny) = nonAcceptingRegex
charClassToString (CMinus CAny (CAlt a)) = if null a then "." else [i|[^#{atomsToString a}]|]
charClassToString (CMinus (CAlt _) CAny) = nonAcceptingRegex
charClassToString (CMinus (CAlt a) (CAlt b)) = if null b then posCCToString a else [i|[#{atomsToString a}--#{atomsToString b}]|]

-- | Converts a positive char class, that is, a char class where the "minus"
-- side is empty, to a standalone Regex string. This will allow optimizations
-- for many inputs (e.g. where the char class is only one character).
posCCToString :: [CharClassAtom] -> String
posCCToString [CDigit] = "\\d"
posCCToString [CChar c] =
  if c `elem` reservedOutsideClass
    then
      ['\\', c]
    else case c of
      '\t' -> "\\t"
      '\n' -> "\\n"
      t -> singleton t
posCCToString cca = "[" <> atomsToString cca <> "]"

-- | Converts a list of char class atoms to a String, to be used internally
-- inside a Regex char class (NOT standalone)
atomsToString :: [CharClassAtom] -> String
atomsToString = concatMap atomToString

-- | Converts a single char class atom to a String, to be used inside a Regex
-- char class (NOT standalone)
atomToString :: CharClassAtom -> String
atomToString (CChar c) =
  if c `elem` reservedInClass
    then ['\\', c]
    else case c of
      '\t' -> "\\t"
      '\n' -> "\\n"
      t -> singleton t
atomToString CDigit = "0-9"
atomToString CLower = "a-z\\u00DF-\\u00F6\\u00F8-\\u00FF"
atomToString CUpper = "A-Z\\u00C0-\\u00D6\\u00D8-\\u00DE"

-- | A string of characters which are reserved inside a char class
reservedInClass :: String
reservedInClass = "-[]^"

-- | A string of characters which are reserved outside a char class
reservedOutsideClass :: String
reservedOutsideClass = "|[]()^$\\+*?{}" -- note, {} is only reserved in multiplier positions
