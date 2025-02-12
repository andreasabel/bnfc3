module BNFC.Backend.Agda.InitState where

import BNFC.CF
import BNFC.Interface.Backend
import BNFC.Prelude
import Data.Map qualified as Map

import BNFC.Backend.Agda.Options
import BNFC.Backend.Agda.State
import BNFC.Backend.Agda.Utilities.ReservedWords
import BNFC.Backend.Agda.Utilities.Utils (AgdaConstraint)
import BNFC.Backend.Common.CF
import BNFC.Backend.Haskell.InitState
import BNFC.Backend.Haskell.Utilities.InitState

agdaInitState
  :: AgdaConstraint b
  => BackendEnv b
  -> Except String (BackendState b)
agdaInitState env =
  let BackendEnv {envLbnf = lbnf, envCompileOpts = globalOpts, envBackendOpts = agdaOpts} = env
   in do
        let hsAstRules = processRules $ _lbnfASTRulesAP lbnf
            agdaAstRules = processASTRulesAgda fNames hsAstRules
            fNames = toList <$> Map.keys (_lbnfFunctions lbnf)
            hsFunctions = processFunctions $ _lbnfFunctions lbnf
            agdaFunctions = processFunctionsAgda hsFunctions
            tokens = sortTokens $ _lbnfTokenDefs lbnf
        hsChecks lbnf
        return
          $ AgdaSt
            globalOpts
            agdaOpts
            (getTokens lbnf)
            hsAstRules
            agdaAstRules
            (processParserRules (_lbnfParserRules lbnf))
            hsFunctions
            agdaFunctions
            tokens

processASTRulesAgda
  :: [String]
  -> [(Type, [(Label, ([Type], (Integer, ARHS)))])]
  -> [(Type, [(Label, [Type])])]
processASTRulesAgda fNames =
  avoidResWordsASTRulesAgda . filterRules fNames . map toAgdaRules

-- | Remove category precedence and ARHS from AST rules.
toAgdaRules
  :: (Type, [(Label, ([Type], (Integer, ARHS)))])
  -> (Type, [(Label, [Type])])
toAgdaRules = second $ map $ second fst

filterRules
  :: [String]
  -> [(Type, [(Label, [Type])])]
  -> [(Type, [(Label, [Type])])]
filterRules fNames =
  filter (not . null . snd) . map (second $ filterLabelsAgdaAST fNames)

-- | Filter @Label@s that will be printed in the Agda AST datatypes.
filterLabelsAgdaAST
  :: [String]
  -> [(Label, [Type])]
  -> [(Label, [Type])]
filterLabelsAgdaAST fNames =
  filter (\(l, _) -> isALabel l && notElem (printLabelName l) fNames)
