{-# LANGUAGE OverloadedStrings #-}

module BNFC.Backend.Haskell.GADT.Utils where

import BNFC.Backend.Haskell.Utilities.Utils

import BNFC.CF

import BNFC.Prelude

import Data.String (fromString)

import Prettyprinter


isTreeType :: (Label, ARHS) -> Bool
isTreeType (_,arhs) = not (null $ printArgs arhs)
  && not (all isItemBuiltin (filter isNTerminal arhs))
