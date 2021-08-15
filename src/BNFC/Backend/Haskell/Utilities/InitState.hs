-- | Utilies for Haskell state initialitation.

module BNFC.Backend.Haskell.Utilities.InitState where

import BNFC.Backend.Haskell.State
import BNFC.Backend.Haskell.Utilities.Lexer

import BNFC.CF

import BNFC.Prelude

import BNFC.Types.Position

import           Data.List (intersperse, sortBy)
import qualified Data.Map as Map

-- | Process AST rules to generate Abstract Syntax and Printer.

processRules :: [String]
                -> ASTRulesAP
                -> [(Type, [(Label, ([Type], Map Integer ARHS))])]
processRules fNames rules = sorted
  where

    -- list sorted according to order categories are declaired in the .cf file.
    sorted = removePosition . snd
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

     -- get position of first rhs associated to a rule.
    minRhsPos :: (Type, [(Label, ([Type], Map Integer (WithPosition ARHS)))])
                  -> Position
    minRhsPos (_,l) = minimum $ wpPos <$> concatMap ( \(_,(_,m)) -> Map.elems m ) l

    -- filtered AST rules list.
    filteredList ::
      [(Type, [(Label, ([Type], Map Integer (WithPosition ARHS)))])]
    filteredList = (\(t,m) -> (t, Map.toList m)) <$> Map.toList filteredRules

    -- filtered AST rules.
    filteredRules =
      Map.filter (\a -> Map.size a /= 0) $ Map.map (filterLabels' fNames) rules

-- | sort functions (define pragma) according to their
-- definition order in the .cf file.

sortFunctions :: Functions -> [(LabelName,Function)]
sortFunctions funs = sorted
  where
    sorted :: [(LabelName, Function)]
    sorted = removePosition . snd <$> sortBy (compare `on` fst) withPos
    removePosition :: (LabelName, WithPosition Function)
                      -> (LabelName, Function)
    removePosition (c,pt) = (c, wpThing pt)
    withPos :: [(Position, (LabelName, WithPosition Function))]
    withPos = zip ( wpPos . snd <$> Map.toList funs) (Map.toList funs)

-- | sort tokens (token pragma) according to their
-- definition order in the .cf file.

sortTokens :: TokenDefs -> [(CatName,TokenDef)]
sortTokens defs = sorted
  where
    sorted :: [(CatName, TokenDef)]
    sorted = removePosition . snd <$> sortBy (compare `on` fst) withPos
    removePosition :: (CatName, WithPosition TokenDef) -> (CatName, TokenDef)
    removePosition (c,pt) = (c, wpThing pt)
    withPos :: [(Position, (CatName, WithPosition TokenDef))]
    withPos = zip ( wpPos . snd <$> Map.toList defs) (Map.toList defs)

-- | get grammar tokens for lexer specification generation.

getTokens :: LBNF -> [Token]
getTokens lbnf = builtins ++ userDefined
  where
    builtins :: [Token]
    builtins =
      if ('I':|"dent") `elem` Map.keys (_lbnfTokenDefs lbnf)
      then (Builtin <$> usedBuiltins) ++ [Identifier]
      else  Builtin <$> usedBuiltins

    userDefined :: [Token]
    userDefined =
      UserDefined . ("T_" ++) . toList . fst
      <$>
      sortTokens (Map.delete ('I':|"dent") (_lbnfTokenDefs lbnf))

    usedBuiltins :: [BuiltinCat]
    usedBuiltins = Map.keys $ _lbnfASTBuiltins lbnf

