{-# LANGUAGE OverloadedStrings #-}

-- | Utilies for Haskell state initialitation.

module BNFC.Backend.Haskell.Utilities.InitState
  ( getTokens
  , processFunctions
  , processParserRules
  , processRules
  , sortTokens
  )
  where

import BNFC.Prelude

import Data.List (sortOn)
import Data.Map qualified as Map

import BNFC.CF
import BNFC.Types.Position

import BNFC.Backend.Common.AbstractSyntax
import BNFC.Backend.Haskell.CF
import BNFC.Backend.Haskell.Utilities.ReservedWords
import BNFC.Backend.Haskell.Utilities.Utils

-- | 'Constructor' with 'Position' information.

type ConstructorWP = (Label, ([Type], (Integer, WithPosition ARHS)))

-- | Process AST rules to generate Abstract Syntax and Printer.

processRules :: ASTRulesAP -> AST
processRules
  = map removePosition
  . sortOn minRhsPos
      -- sort categories according to order of appearance in the .cf file
  . map (second $ sortOn (wpPos . snd . snd . snd) . Map.toList)
      -- sort rules per category in order of appearance
  . Map.toList
  where

    -- remove position from ARHS.
    removePosition
      :: (Type, [ConstructorWP])
      -> (Type, [Constructor])
    removePosition = second $ map $ second $ second $ second $ wpThing

     -- get position of first rhs associated to a rule.
    minRhsPos :: (Type, [ConstructorWP]) -> Position
    minRhsPos = minimum . map (wpPos . snd . snd . snd) . snd

-- | Sort tokens (token pragma) according to their
-- definition order in the .cf file.

sortTokens :: TokenDefs -> [(CatName,TokenDef)]
sortTokens
  = map (second wpThing)  -- remove positions
  . sortOn (wpPos . snd)  -- sort by position
  . Map.toList

-- | Get grammar tokens for lexer specification generation.

getTokens :: LBNF -> [Token]
getTokens lbnf = builtins ++ userDefined
  where
    hasIdent :: Bool
    hasIdent = hasIdentifier $ _lbnfTokenDefs lbnf

    builtins :: [Token]
    builtins =
      applyWhen hasIdent (Identifier :) $
      map Builtin $
      Map.keys $
      _lbnfParserBuiltins lbnf

    userDefined :: [Token]
    userDefined =
      map (UserDefined . fst) $
      sortTokens $
      applyWhen hasIdent (Map.delete ('I':|"dent")) $
      _lbnfTokenDefs lbnf

-- | Sort functions (define pragma) and avoid reserved words.

processFunctions :: Functions -> [(LabelName,Function)]
processFunctions = map sanitizeFunction . sortFunctions

-- | Sort functions (define pragma) according to their
-- definition order in the .cf file.

sortFunctions :: Functions -> [(LabelName,Function)]
sortFunctions
  = map (second wpThing) -- remove position
  . sortOn (wpPos . snd) -- sort by appearance in .cf file
  . Map.toList

-- | Sort parser rules and avoid reserved words.

processParserRules :: ParserRules -> [ParserRuleGroup]
processParserRules =
  map (second $ map $ second sanitizeRuleLabel) . sortParserRules

-- | Sort parser rules according to their
-- definition order in the .cf file.

sortParserRules :: ParserRules -> [ParserRuleGroup]
sortParserRules
  = map (second $ map (second wpThing) . sortOn (wpPos . snd) . Map.toList)
      -- sort rule group by appearance in .cf file; then remove position
  . sortOn getMinPos
      -- sort categories by appearance in .cf file
  . Map.toList
  where
    getMinPos :: (Cat, Map RHS (WithPosition RuleLabel)) -> Position
    getMinPos = minimum . map wpPos . Map.elems . snd

-- | Avoid reserved words in functions from @define@ pragmas.

sanitizeFunction :: (LabelName, Function)
              -> (LabelName, Function)
sanitizeFunction (l, f) = (avoidReservedWords1 l, sanitizeFun f)

sanitizeFun :: Function -> Function
sanitizeFun f@Function{ funPars = params, funBody = body } =
  f{ funPars = sanitizePars params, funBody = sanitizeBody body }

sanitizePars :: [Parameter] -> [Parameter]
sanitizePars pars = sanitizePar <$> pars

sanitizePar :: Parameter -> Parameter
sanitizePar p = p { paramName = avoidReservedWords1 $ paramName p}

sanitizeBody :: Exp -> Exp
sanitizeBody = \case
  App l t exps     -> App (sanitizeLabel l) t (map sanitizeBody exps)
  Var p            -> Var $ sanitizePar p
  e@(LitInteger _) -> e
  e@(LitDouble _)  -> e
  e@(LitChar _)    -> e
  e@(LitString _)  -> e

-- | Avoid reserved words in parser rules labels.

sanitizeRuleLabel :: RuleLabel -> RuleLabel
sanitizeRuleLabel rl = rl { ruleLabel = sanitizeLabel $ ruleLabel rl}

sanitizeLabel :: Label -> Label
sanitizeLabel = \case
  l@LId{}    -> l
  LDef lName -> LDef $ avoidReservedWords1 lName
  LWild      -> LWild
  LNil       -> LNil
  LSg        -> LSg
  LCons      -> LCons
