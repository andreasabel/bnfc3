{-# LANGUAGE AllowAmbiguousTypes #-}

-- | Backend-specific checking
module BNFC.Check.Backend where

import Control.Monad.Extra (mapMaybeM)
import Data.Map qualified as Map

import BNFC.Backend.CommonInterface.Backend
  ( Backend
  , BackendOptions
  , BackendState
  , initState
  , renameCategory
  , renameDefine
  , renameLabel
  )
import BNFC.Backend.CommonInterface.Rename
import BNFC.CF
import BNFC.Check.Monad
  ( Check
  , FatalError (BackendInitFailed, RejectedName, RenamingCollides)
  , MonadCheck (..)
  , Warning (DefineRename, LabelRename)
  )
import BNFC.Options.GlobalOptions (GlobalOptions)
import BNFC.Prelude
import BNFC.Types.Position

checkLBNF
  :: forall b
   . Backend b
  => GlobalOptions
  -> BackendOptions b
  -> LBNF
  -> Check (LBNF, BackendState b)
checkLBNF global local bnf = do
  renamed <-
    renameLabels (renameLabel @b) bnf >>= renameDefines (renameDefine @b)
  -- >>= renameCategories (renameCategory @b)
  -- renameTwo <- renameDefines config renameOne
  -- renameThree <- renameCategories config renameTwo
  let resultState = runExcept $ initState @b renamed global local
  initialState <- case resultState of
    Left err -> fatalError (BackendInitFailed err)
    Right s -> pure s
  newState <- checkFeatures @b global local initialState renamed
  pure (renamed, newState)

checkFeatures
  :: Backend b
  => GlobalOptions
  -> BackendOptions b
  -> BackendState b
  -> LBNF
  -> Check (BackendState b)
checkFeatures _ _ s _ = pure s

-- | Renames the labels of the LBNF file according to the label renaming rule
renameLabels :: Rule -> LBNF -> Check LBNF
renameLabels rule lbnf = toRename rule labels LabelRename >>= (foldM folder lbnf)
 where
  labels :: [WithPosition Text1]
  labels = mapMaybe (extractLabel ordinary) (concatMap Map.elems (Map.elems (_lbnfParserRules lbnf)))
   where
    ordinary :: Label -> Maybe Text1
    ordinary (LId n) = Just (fromString1 n)
    ordinary _ = Nothing

-- | Renames the defines of the LBNF file according to the define renaming rule
renameDefines :: Rule -> LBNF -> Check LBNF
renameDefines rule lbnf = toRename rule defines DefineRename >>= (foldM folder lbnf)
 where
  defines :: [WithPosition Text1]
  defines = mapMaybe (extractLabel define) (concatMap Map.elems (Map.elems (_lbnfParserRules lbnf)))
   where
    define :: Label -> Maybe Text1
    define (LDef n) = Just (fromString1 n)
    define _ = Nothing

-- | Checks what items needs renaming according to a given rule
toRename
  :: Rule
  -- ^ The renaming rule
  -> [WithPosition Text1]
  -- ^ The items to possibly rename
  -> (Text1 -> Text1 -> Warning)
  -- ^ Function generating a warning for items to rename
  -> Check [(WithPosition Text1, Text1)]
  -- ^ The final list of what to rename with what, or an error if a name was rejected
toRename rule items warning = (flip mapMaybeM) items $ \item -> case decide rule (wpThing item) of
  Unchanged -> pure Nothing
  Changed new ->
    atPosition (wpPos item) (warn (warning (wpThing item) new))
      >> (pure $ Just (item, new))
  Rejected -> ((atPosition (wpPos item)) (fatalError (RejectedName item)))

-- | Foldable version of @renameLabelAndDefine@. Takes LBNF data together with
-- what to rename, and to what, runs @renameLabelAndDefine@ on it and returns
-- the new LBNF data.
folder :: LBNF -> (WithPosition Text1, Text1) -> Check LBNF
folder bnf (oldName, newName) = do
  case Map.lookup (toString1 newName) (_lbnfSignature bnf) of
    Just (WithPosition pos _) -> fatalError (RenamingCollides oldName (WithPosition pos newName))
    Nothing -> pure ()
  pure $ renameLabelAndDefine (wpThing oldName) newName bnf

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
renameLabelAndDefine from to lbnf =
  lbnf
    { _lbnfSignature = newSig
    , _lbnfFunctions = newFunc
    , _lbnfASTRules = newAst
    , _lbnfASTRulesAP = newAstAp
    , _lbnfParserRules = newParserRules
    }
 where
  newSig = Map.mapKeys ifThen (_lbnfSignature lbnf)
  newFunc = Map.mapKeys ifThen (_lbnfFunctions lbnf)
  newAst = Map.map (Map.mapKeys ifThenL) (_lbnfASTRules lbnf)
  newAstAp = Map.map (Map.mapKeys ifThenL) (_lbnfASTRulesAP lbnf)
  newParserRules = Map.map (Map.map (fmap ifThenR)) (_lbnfParserRules lbnf)

  ifThenR :: RuleLabel -> RuleLabel
  ifThenR (RuleLabel origin label) = RuleLabel origin (ifThenL label)

  ifThenL :: Label -> Label
  ifThenL = \case
    (LId ident) -> LId (ifThen ident)
    (LDef def) -> LDef (ifThen def)
    x -> x

  ifThen :: LabelName -> LabelName
  ifThen is | is == toString1 from = toString1 to
  ifThen is = is
