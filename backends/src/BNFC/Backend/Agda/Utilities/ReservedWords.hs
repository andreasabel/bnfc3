module BNFC.Backend.Agda.Utilities.ReservedWords where

import BNFC.CF
import BNFC.Interface.Rename as R
import BNFC.Prelude

import BNFC.Backend.Common.Utils

-- | A list of Agda keywords that would clash with generated names.
agdaReservedWords :: [String]
agdaReservedWords =
  [ "abstract"
  , "codata"
  , "coinductive"
  , "constructor"
  , "data"
  , "do"
  , "eta-equality"
  , "field"
  , "forall"
  , "hiding"
  , "import"
  , "in"
  , "inductive"
  , "infix"
  , "infixl"
  , "infixr"
  , "instance"
  , "let"
  , "macro"
  , "module"
  , "mutual"
  , "no-eta-equality"
  , "open"
  , "overlap"
  , "pattern"
  , "postulate"
  , "primitive"
  , "private"
  , "public"
  , "quote"
  , "quoteContext"
  , "quoteGoal"
  , "quoteTerm"
  , "record"
  , "renaming"
  , "rewrite"
  , "Set"
  , "syntax"
  , "tactic"
  , "unquote"
  , "unquoteDecl"
  , "unquoteDef"
  , "using"
  , "variable"
  , "where"
  , "with"
  ]

-- | Turn identifier to non-capital identifier.
--   Needed, since in Agda a constructor cannot overload a data type
--   with the same name.
--
-- >>> map agdaLower ["SFun","foo","ABC","HelloWorld","module","Type_int","C1"]
-- ["sFun","foo","aBC","helloWorld","module'","type-int","c1"]
agdaLower :: String1 -> String1
agdaLower (x :| xs) = fromJust . R.applyRule' rule $ (toLower x :| xs)

rule :: R.Rule
rule =
  R.Sequence
    (R.modifyingAll (R.replacing "_" "-"))
    (R.modifying (R.setPattern (pack <$> agdaReservedWords)) (R.Appending "'"))

constructorName :: String -> String
constructorName [] = []
constructorName (x : xs) = toList . fromJust . R.applyRule' rule $ (toLower x :| xs)

avoidAgdaReservedWords :: String1 -> String1
avoidAgdaReservedWords = fromJust . R.applyRule' rule

avoidResWordsASTRulesAgda
  :: [(Type, [(Label, [Type])])]
  -> [(Type, [(Label, [Type])])]
avoidResWordsASTRulesAgda = map $ second $ map $ second $ map avoidResWordsType

avoidResWordsType :: Type -> Type
avoidResWordsType = \case
  BaseType bc -> BaseType $ avoidResWordsBaseCat bc
  ListType ty -> ListType $ avoidResWordsType ty

avoidResWordsCat :: Cat -> Cat
avoidResWordsCat = \case
  Cat bc -> Cat $ avoidResWordsBaseCat bc
  ListCat ca -> ListCat $ avoidResWordsCat ca
  CoerceCat ne n -> CoerceCat (avoidAgdaReservedWords ne) n

avoidResWordsBaseCat :: BaseCat -> BaseCat
avoidResWordsBaseCat = \case
  BuiltinCat bc -> BuiltinCat bc
  IdentCat ic -> IdentCat ic
  TokenCat ne -> TokenCat $ avoidAgdaReservedWords ne
  BaseCat ne -> BaseCat $ avoidAgdaReservedWords ne

lowerLabel :: Label -> Label
lowerLabel = \case
  LId name -> LId $ agdaLower name
  LDef name -> LDef $ agdaLower name
  LWild -> LWild
  LNil -> LNil
  LCons -> LCons
  LSg -> LSg
  LSnoc -> LSnoc

-- Apply agdaLower function to user defined functions names and body labels.
-- Check for Agda reserved words.
processFunctionsAgda
  :: [(LabelName, Function)]
  -> [(LabelName, Function)]
processFunctionsAgda = map processFunction
 where
  processFunction :: (LabelName, Function) -> (LabelName, Function)
  processFunction (label, fun) = (agdaLower label, sanitizeFun fun)

sanitizeFun :: Function -> Function
sanitizeFun f@Function {funPars = params, funBody = body} =
  f {funPars = sanitizePars params, funBody = sanitizeBody body}

sanitizePars :: [Parameter] -> [Parameter]
sanitizePars = map sanitizePar

sanitizePar :: Parameter -> Parameter
sanitizePar p = p {paramName = avoidAgdaReservedWords $ paramName p}

sanitizeBody :: Exp -> Exp
sanitizeBody = \case
  App l t exps -> App (lowerLabel l) t (map sanitizeBody exps)
  Var p -> Var $ sanitizePar p
  e@(LitInteger _) -> e
  e@(LitDouble _) -> e
  e@(LitChar _) -> e
  e@(LitString _) -> e
