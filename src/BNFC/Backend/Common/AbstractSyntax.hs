-- | Common types and definitions for manipulating abstract syntax in the backends.

module BNFC.Backend.Common.AbstractSyntax where

import BNFC.Prelude
import BNFC.CF
import BNFC.Backend.Common.CF

import Data.Map qualified as Map


-- | The abstract syntax is given by a list of types and their 'Constructor's.
type AST = [(Type, [Constructor])]

-- | A 'Constructor' is given by its name 'Label', field 'Type's, precedence,
--   and original definition 'ARHS'.
type Constructor = (Label, ([Type], (Integer, ARHS)))

-- | A parser rule group is a non-terminal 'Cat' together with a list of rules
--   given by a 'RHS' and a 'RuleLabel'.
type ParserRuleGroup = (Cat, [(RHS, RuleLabel)])

-- -- | Filter @Label@s that will be printed in the AST datatypes.

-- filterLabelsAST
--   :: (String -> Bool)
--        -- ^ Keep this constructor?
--   -> [Constructor]
--   -> [Constructor]
-- filterLabelsAST keep =
--   filter $ \(l,_) -> isALabel l && keep (printLabelName l)

-- -- | Filter @Label@s that will be printed in the Pretty printer.

-- filterLabelsPrinter
--   :: (String -> Bool)
--        -- ^ Keep this constructor?
--   -> [Constructor]
--   -> [Constructor]
-- filterLabelsPrinter keep =
--   filter $ \(l,_) -> isPLabel l && keep (printLabelName l)

-- | Filter @Label@s that will be printed in the AST datatypes.

filterLabelsAST :: [String]
                -> [(Label, ([Type], (Integer, ARHS)))]
                -> [(Label, ([Type], (Integer, ARHS)))]
filterLabelsAST fNames =
  filter (\(l,_) -> isALabel l && notElem (printLabelName l) fNames)

-- | Filter @Label@s that will be printed in the Pretty printer.

filterLabelsPrinter :: [String]
                    -> [(Label, ([Type], (Integer, ARHS)))]
                    -> [(Label, ([Type], (Integer, ARHS)))]
filterLabelsPrinter fNames =
  filter (\(l,_) -> isPLabel l && notElem (printLabelName l) fNames)

-- | Filter AST rules.

filterASTRules :: LBNF -> AST -> AST
filterASTRules lbnf =
  filter (not . null . snd)
  . map (second $ filterLabelsAST fNames)

  where

  -- Function names.
  fNames :: [String]
  fNames = toList <$> Map.keys (_lbnfFunctions lbnf)
