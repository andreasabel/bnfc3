{-# LANGUAGE QuasiQuotes #-}

module BNFC.Backend.Rust.Utilities.Regex where

import BNFC.Prelude
import BNFC.Types.Regex
import BNFC.Utils.List2 qualified as L2
import Data.String.Interpolate (i)

testRegex :: Regex
testRegex = rPlus (RChar (CMinus (CAlt [CLower, CUpper]) (CAlt [CUpper])))

regexToText :: Regex -> Text
regexToText = pack . regexToString

regexToString :: Regex -> String
regexToString = \case
  RChar cl -> charClassToString cl
  RAlts regexes -> concat . L2.toList $ L2.intersperse "|" (fmap regexToString regexes)
  RMinus _ _ -> error "RMinus not supported"
  REps -> ""
  RSeqs seqs -> concatMap regexToString seqs
  RStar r -> regexToString r <> "*"
  RPlus r -> regexToString r <> "+"
  ROpt r -> regexToString r <> "?"

nonAcceptingRegex :: String
nonAcceptingRegex = error "Non-accepting regex"

charClassToString :: CharClass -> String
charClassToString (CMinus CAny CAny) = error nonAcceptingRegex
charClassToString (CMinus CAny (CAlt a)) = if null a then "." else [i|[^#{altToString a}]|]
charClassToString (CMinus (CAlt _) CAny) = error nonAcceptingRegex
charClassToString (CMinus (CAlt a) (CAlt b)) = if null b then [i|[#{altToString a}]|] else [i|[#{altToString a}--#{altToString b}]|]

altToString :: [CharClassAtom] -> String
altToString = concatMap atomToString

atomToString :: CharClassAtom -> String
atomToString (CChar c) =
  if c `elem` reserved
    then ['\\', c]
    else case c of
      '\t' -> "\\t"
      '\n' -> "\\n"
      t -> singleton t
atomToString CDigit = "0-9"
atomToString CLower = "a-z\\u00DF-\\u00F6\\u00F8-\\u00FF"
atomToString CUpper = "A-Z\\u00C0-\\u00D6\\u00D8-\\u00DE"

reserved :: String
reserved = "-[]^"
