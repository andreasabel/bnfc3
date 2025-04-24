{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Backend-specific checking
module BNFC.Check.Backend where

import Data.Map qualified as Map
import Data.Set qualified as Set

import BNFC.CF
import BNFC.Check.Messages
import BNFC.Check.Monad
import BNFC.Interface
import BNFC.Prelude
import BNFC.Types.Position
import BNFC.Types.Regex (hasRMinus)

-- | Runs the backend-compatibility check on the given LBNF grammar. This check ensures that all
-- labels, defines, and categories follows the given rules, as well as ensuring the feature set that
-- the backend supports is sufficient for compiling the given grammar.
checkLBNF
  :: forall b
   . Backend b
  => CompileOptions
  -> BackendOptions b
  -> LBNF
  -> Check (LBNF, BackendState b)
checkLBNF globalOpts backendOpts lbnf = do
  renamed <-
    renameLabels (labelRule @b) lbnf
      >>= renameDefines (defineRule @b)
      >>= renameCategories (categoryRule @b)
      >>= renameFnArgs (argRule @b)
  let env = BackendEnv {envLbnf = renamed, envCompileOpts = globalOpts, envBackendOpts = backendOpts}
      resultState = runExcept $ initState @b env
  initialState <- case resultState of
    Left err -> instantError (BackendInitFailed err)
    Right s -> pure s
  newState <- checkFeatures @b globalOpts backendOpts initialState renamed
  pure (renamed, newState)

-- | Checks that all features required for compiling the LBNF grammar is supported by the given
-- backend with the configured options. For each required feature that is unsupported, an
-- error is emitted.
checkFeatures
  :: forall b
   . Backend b
  => CompileOptions
  -> BackendOptions b
  -> BackendState b
  -> LBNF
  -> Check (BackendState b)
checkFeatures co bo st lbnf = do
  supportGate DuplicateNames catLabelCollide st
    >>= supportGate LayoutSyntax (layoutsAreUsed lbnf)
    >>= supportGate Makefile (optMakeFile co)
    >>= supportGate PositionTokens (hasPositionToken lbnf)
    >>= supportGate RegexMinus hasRegexMinus
 where
  hasRegexMinus = any (hasRMinus . regexToken . wpThing) $ Map.elems (_lbnfTokenDefs lbnf)

  catLabelCollide :: Bool
  catLabelCollide = not . Set.null $ Set.intersection labels cats
   where
    labels :: Set String1
    labels = Set.fromList . Map.keys $ _lbnfSignature lbnf

    cats :: Set String1
    cats = Set.fromList . (mapMaybe catName) . Map.keys $ _lbnfASTRules lbnf

    catName :: Cat -> Maybe String1
    catName (Cat (TokenCat name)) = Just name
    catName (Cat (BaseCat name)) = Just name
    catName (Cat _) = Nothing
    catName (ListCat cat) = catName cat
    catName (CoerceCat name _) = Just name

  supportGate
    :: Feature -> Bool -> BackendState b -> Check (BackendState b)
  supportGate _ False st' = pure st'
  supportGate feat True st' = do
    let support = checkFeature $ getFeature feat (features @b)
    let (result, newSt, _logs) = runBackendExec @b support env st'
    if result
      then return newSt
      else deferredError (FeatureNotSupported feat) >> return newSt
   where
    env = BackendEnv {envLbnf = lbnf, envCompileOpts = co, envBackendOpts = bo}

-- | Renames the labels of the LBNF file according to the label renaming rule
renameCategories :: Rule -> LBNF -> Check LBNF
renameCategories rule lbnf = toRename rule cats CategoryRename >>= foldM folderCat lbnf
 where
  cats :: [WithPosition Text1]
  cats = uniqify (mapMaybe (ebc2 . (\(c, m) -> WithPosition (fromJust (findPos m)) c)) allCats)
   where
    uniqify :: [WithPosition Text1] -> [WithPosition Text1]
    uniqify = Set.toList . Set.fromList

    -- Note: This may not be correct. If we only have coerced categories but no base category, what happens?
    -- Should we make this unique?
    ebc2 :: WithPosition Cat -> Maybe (WithPosition Text1)
    ebc2 wpc = maybeWp (fmap extractBaseCat wpc)

    extractBaseCat :: Cat -> Maybe Text1
    -- todo: token cats?
    extractBaseCat (Cat (BaseCat bc)) = Just (fromString1 bc)
    extractBaseCat (CoerceCat cn _) = Just (fromString1 cn)
    extractBaseCat _ = Nothing

    allCats :: [(Cat, Map RHS (WithPosition RuleLabel))]
    allCats = Map.toList (_lbnfParserRules lbnf)

    findPos :: Map a (WithPosition b) -> Maybe Position
    findPos m = case Map.toList m of
      [] -> Nothing
      ((_, x) : _) -> Just $ wpPos x

-- | Renames the labels of the LBNF file according to the label renaming rule
renameLabels :: Rule -> LBNF -> Check LBNF
renameLabels rule lbnf = toRename rule labels LabelRename >>= foldM folderLabel lbnf
 where
  labels :: [WithPosition Text1]
  labels = concatMap (mapMaybe (extractLabel ordinary) . Map.elems) (Map.elems (_lbnfParserRules lbnf))
   where
    ordinary :: Label -> Maybe Text1
    ordinary (LId n) = Just (fromString1 n)
    ordinary _ = Nothing

-- | Renames the defines of the LBNF file according to the define renaming rule
renameDefines :: Rule -> LBNF -> Check LBNF
renameDefines rule lbnf = toRename rule defines DefineRename >>= foldM folderLabel lbnf
 where
  defines :: [WithPosition Text1]
  defines = concatMap (mapMaybe (extractLabel define) . Map.elems) (Map.elems (_lbnfParserRules lbnf))
   where
    define :: Label -> Maybe Text1
    define (LDef n) = Just (fromString1 n)
    define _ = Nothing

renameFnArgs :: Rule -> LBNF -> Check LBNF
renameFnArgs rule lbnf = mapM (mapM handleFn) (_lbnfFunctions lbnf) <&> \funcs -> lbnf {_lbnfFunctions = funcs}
 where
  handleFn :: Function -> Check Function
  handleFn fn = do
    (params, body, _) <- renameParams initialSet (funPars fn) (funBody fn)
    return $ fn {funPars = params, funBody = body}
   where
    initialSet = Set.fromList . map fromString1 . map paramName $ funPars fn

  renameParams :: Set Text1 -> [Parameter] -> Exp -> Check ([Parameter], Exp, Set Text1)
  renameParams occupied [] e = return ([], e, occupied)
  renameParams occupied (x : xs) e = do
    (newParam, newExp, newSet) <- renameParam occupied x e
    (rest, final, fs) <- renameParams newSet xs newExp
    return (newParam : rest, final, fs)

  renameParam :: Set Text1 -> Parameter -> Exp -> Check (Parameter, Exp, Set Text1)
  renameParam occupied param body = case decide rule origName of
    Changed newName -> if newName == origName then ret else doRename newName
    Unchanged -> ret
    Rejected -> (deferredError (RejectedName origName)) >> ret
   where
    origName :: Text1
    origName = fromString1 . paramName $ param
    ret = return (param, body, occupied)
    doRename newName =
      if newName `Set.member` occupied
        then
          (deferredError (RenamingCollides origName (WithPosition' Nothing newName))) >> ret
        else
          let newSet = Set.insert newName . Set.delete origName $ occupied
              newParam = param {paramName = toString1 newName}
              newExp = rename body
               where
                rename :: Exp -> Exp
                rename = \case
                  Var p -> Var (if paramName p == paramName param then newParam else p)
                  App f t e -> App f t (map rename e)
                  abc -> abc
           in return (newParam, newExp, newSet)

data ToRename = ToRename {trFrom :: Text1, trTo :: Text1, firstSeen :: Position}

instance Eq ToRename where
  ToRename a1 b1 _ == ToRename a2 b2 _ = a1 == a2 && b1 == b2

instance Ord ToRename where
  compare (ToRename a1 b1 _) (ToRename a2 b2 _) = compare (a1, b1) (a2, b2)

-- | Checks what items needs renaming according to a given rule
toRename
  :: Rule
  -- ^ The renaming rule
  -> [WithPosition Text1]
  -- ^ The items to possibly rename
  -> (Text1 -> Text1 -> Informative)
  -- ^ Function generating a warning for items to rename
  -> Check (Set ToRename)
  -- ^ The final list of what to rename with what, or an error if a name was rejected
toRename rule items infoFn = foldM checkRule Set.empty items >>=/ logInfo
 where
  logInfo :: Set ToRename -> Check ()
  logInfo = mapM_ $ \(ToRename f t p) -> atPosition p $ info $ infoFn f t

  checkRule :: Set ToRename -> WithPosition Text1 -> Check (Set ToRename)
  checkRule setRename (WithPosition position oldName) = case decide rule oldName of
    Changed newName ->
      let tr = ToRename {trFrom = oldName, trTo = newName, firstSeen = position}
       in pure $ Set.insert tr setRename
    Unchanged -> pure setRename
    Rejected -> atPosition position (deferredError (RejectedName oldName)) >> pure setRename

folderCat :: LBNF -> ToRename -> Check LBNF
folderCat = folder renameCat

folderLabel :: LBNF -> ToRename -> Check LBNF
folderLabel = folder renameLabelAndDefine

-- | Foldable version of @renameLabelAndDefine@/@renameCategory@. Takes LBNF data together with
-- what to rename, and to what, runs @renameLabelAndDefine@ on it and returns
-- the new LBNF data.
folder :: (Text1 -> Text1 -> LBNF -> LBNF) -> LBNF -> ToRename -> Check LBNF
folder f bnf (ToRename {trFrom = oldName, trTo = newName, firstSeen = pos}) =
  case Map.lookup (toString1 newName) (_lbnfSignature bnf) of
    Just (WithPosition collisionPoint _) ->
      atPosition
        pos
        (deferredError (RenamingCollides oldName (WithPosition' (Just collisionPoint) newName)))
        >> pure bnf
    Nothing -> pure $ f oldName newName bnf

extractLabel
  :: (Label -> Maybe a) -> WithPosition RuleLabel -> Maybe (WithPosition a)
extractLabel f = maybeWp . fmap (f . ruleLabel)

-- | Transposes a @WithPosition (Maybe a)@ to a @Maybe (WithPosition a)@
maybeWp :: WithPosition (Maybe a) -> Maybe (WithPosition a)
maybeWp wp = case wpThing wp of
  Nothing -> Nothing
  Just a -> Just wp {wpThing = a}

-- | Unconditionally changes the name of a label to a new name, for both
-- labels and defines. May overwrite names.
renameLabelAndDefine
  :: Text1
  -- ^ The label or define name to rename
  -> Text1
  -- ^ What to rename it to
  -> LBNF
  -- ^ The structure in which to rename
  -> LBNF
renameLabelAndDefine old new lbnf =
  lbnf
    { _lbnfSignature = newSig
    , _lbnfFunctions = newFunc
    , _lbnfASTRules = newAst
    , _lbnfASTRulesAP = newAstAp
    , _lbnfParserRules = newParserRules
    }
 where
  newSig = Map.mapKeys ifThen (_lbnfSignature lbnf)
  newFunc = Map.map (fmap mapFn) . Map.mapKeys ifThen $ _lbnfFunctions lbnf
  newAst = Map.map (Map.mapKeys ifThenL) (_lbnfASTRules lbnf)
  newAstAp = Map.map (Map.mapKeys ifThenL) (_lbnfASTRulesAP lbnf)
  newParserRules = Map.map (Map.map (fmap ifThenR)) (_lbnfParserRules lbnf)

  mapFn :: Function -> Function
  mapFn (Function params exp ty) = Function params (mapExp exp) ty

  mapExp :: Exp -> Exp
  mapExp (App label ty exps) = App (ifThenL label) ty (mapExp <$> exps)
  mapExp e = e

  ifThenR :: RuleLabel -> RuleLabel
  ifThenR (RuleLabel origin label) = RuleLabel origin (ifThenL label)

  ifThenL :: Label -> Label
  ifThenL = \case
    (LId ident) -> LId (ifThen ident)
    (LDef def) -> LDef (ifThen def)
    x -> x

  ifThen :: LabelName -> LabelName
  ifThen is | is == toString1 old = toString1 new
  ifThen is = is

-- | Unconditionally changes the name of a category to a new name.
-- May overwrite names.
renameCat
  :: Text1
  -- ^ The category name to rename
  -> Text1
  -- ^ What to rename it to
  -> LBNF
  -- ^ The structure in which to rename
  -> LBNF
renameCat old new lbnf =
  lbnf
    { _lbnfSignature = newSigs
    , _lbnfFunctions = newFns
    , _lbnfASTRules = newAST
    , _lbnfASTRulesAP = newASTAp
    , _lbnfParserRules = newParser
    , _lbnfEntryPoints = newEntry
    , _lbnfTokenDefs = newTokenDefs
    }
 where
  -- Signature, Functions, ASTRules, ASTRulesAp, ParserRules, EntryPoints, TokenDefs
  newSigs :: Signature
  newSigs = Map.map (fmap ifThenFT) (_lbnfSignature lbnf)

  newFns :: Functions
  newFns = Map.map (fmap ifThenFn) (_lbnfFunctions lbnf)

  newAST :: ASTRules
  newAST = Map.map (Map.map (fmap mapARuleRHS)) . Map.mapKeys ifThenC $ _lbnfASTRules lbnf

  newASTAp :: ASTRulesAP
  newASTAp = Map.map (Map.map m) . Map.mapKeys ifThenT $ _lbnfASTRulesAP lbnf
   where
    m :: ([Type], (Integer, WithPosition ARHS)) -> ([Type], (Integer, WithPosition ARHS))
    m (tys, (i, arhs)) = (ifThenT <$> tys, (i, fmap mapARHS arhs))

  newParser :: ParserRules
  newParser = Map.mapKeys ifThenC . Map.map (Map.mapKeys mapARHS) $ _lbnfParserRules lbnf

  newEntry :: EntryPoints
  newEntry = Map.mapKeys ifThenC (_lbnfEntryPoints lbnf)

  newTokenDefs :: TokenDefs
  newTokenDefs = Map.mapKeys ifThen (_lbnfTokenDefs lbnf)

  mapARuleRHS :: ARuleRHS -> ARuleRHS
  mapARuleRHS (ARuleRHS origin parsable rhs) = ARuleRHS origin parsable (mapARHS rhs)

  mapARHS :: RHS' a -> RHS' a
  mapARHS = fmap f
   where
    f (Terminal a) = Terminal a
    f (NTerminal cat) = NTerminal (ifThenC cat)

  ifThenFn :: Function -> Function
  ifThenFn (Function params body ty) = Function (paramMap <$> params) (expMap body) (ifThenT ty)
   where
    paramMap :: Parameter -> Parameter
    paramMap (Parameter name t) = Parameter name (ifThenT t)
    expMap :: Exp -> Exp
    expMap (App lab fnty exps) = App lab (ifThenFT fnty) (expMap <$> exps)
    expMap e = e

  ifThenFT :: FunType -> FunType
  ifThenFT (FunType tt argType) = FunType (ifThenT tt) (ifThenT <$> argType)

  ifThenT :: Type -> Type
  ifThenT (BaseType bc) = BaseType (ifThenB bc)
  ifThenT (ListType lt) = ListType (ifThenT lt)

  ifThenC :: Cat -> Cat
  -- TODO: What to do with builtins?
  ifThenC (Cat a) = Cat (ifThenB a)
  ifThenC (ListCat c) = ifThenC c
  ifThenC (CoerceCat c i) = CoerceCat (ifThen c) i

  ifThenB :: BaseCat -> BaseCat
  ifThenB (BaseCat cn) = BaseCat (ifThen cn)
  -- TODO: What to do with tokens? Need to rename them too?
  ifThenB others = others

  ifThen :: CatName -> CatName
  ifThen is | is == toString1 old = toString1 new
  ifThen is = is
