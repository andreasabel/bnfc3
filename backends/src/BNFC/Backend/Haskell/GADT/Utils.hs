{-# LANGUAGE OverloadedStrings #-}

module BNFC.Backend.Haskell.GADT.Utils where

import BNFC.CF
import BNFC.Prelude

import BNFC.Backend.Common.CF
import BNFC.Backend.Haskell.Utilities.Utils

isTreeType :: (Label, ARHS) -> Bool
isTreeType (_, arhs) =
  not (null $ printArgs arhs)
    && not (all isItemBuiltin (filter isNTerminal arhs))
