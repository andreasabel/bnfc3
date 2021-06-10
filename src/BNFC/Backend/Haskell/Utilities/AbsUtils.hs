module BNFC.Backend.Haskell.Utilities.AbsUtils where

import BNFC.CF

import BNFC.Prelude

import BNFC.Types.Position

import qualified Data.Map     as Map
import           Data.List   (intersperse, sortBy)

import qualified Data.Map as Map

-- | Utilies for the Haskell abstract syntax.

-- | process AST rules before generating AST.

processRules :: [String]
                -> ASTRulesAP
                -> [(Type, [(Label, ([Type], Map Integer ARHS))])]
processRules fNames rules = sorted
  where
    -- filtered AST rules.
    filteredRules =
      Map.filter (\a -> Map.size a /= 0) $ Map.map (filterLabels fNames) rules

    -- filtered AST rules list.
    filteredList ::
      [(Type, [(Label, ([Type], Map Integer (WithPosition ARHS)))])]
    filteredList = (\(t,m) -> (t, Map.toList m)) <$> Map.toList filteredRules

    -- get position of first rhs associate a rule.
    minRhsPos :: (Type, [(Label, ([Type], Map Integer (WithPosition ARHS)))])
                  -> Position
    --minRhsPos (_,l) = minimum $ ( \(_,(_,(_,arhs))) -> wpPos arhs ) <$> l
    minRhsPos (_,l) = minimum $ wpPos <$> concatMap ( \(_,(_,m)) -> Map.elems m ) l

    -- list sorted according to order categories are declaired in the .cf file.
    sorted = (removePosition . snd)
              <$>
              sortBy (compare `on` fst) withMinPos

    -- remove position from ARHS.
    removePosition :: (Type, [(Label, ([Type], Map Integer (WithPosition ARHS)))])
      -> (Type, [(Label, ([Type], Map Integer ARHS))])
    removePosition (t,l) =
      (t, ( \(la,(ts,m)) -> (la,(ts, Map.map (\(WithPosition _ arhs) -> arhs) m )) ) <$> l)

    -- associate first rhs position to each category (type).
    withMinPos ::
      [(Position, (Type, [(Label, ([Type], Map Integer (WithPosition ARHS)))]))]
    withMinPos = zip (minRhsPos <$> filteredList) filteredList
