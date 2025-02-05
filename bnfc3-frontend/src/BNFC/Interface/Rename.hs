module BNFC.Interface.Rename (module X) where

import BNFC.Interface.Rename.Decision as X
import BNFC.Interface.Rename.Pattern as X
import BNFC.Interface.Rename.Rule as X
import BNFC.Interface.Rename.Transform as X

import Data.List (find, isPrefixOf, isSuffixOf)
import Data.Map qualified as M
import Data.Set qualified as S
import Data.Text qualified as T

import BNFC.Prelude
