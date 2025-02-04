{-# LANGUAGE AllowAmbiguousTypes #-}

-- | Backend-specific checking
module BNFC.Check.Backend where

import BNFC.Backend.CommonInterface.Backend (Backend, BackendOptions)
import BNFC.Backend.CommonInterface.Rename
import BNFC.CF
import BNFC.Check.Monad (Check, FatalError (RejectedName, RenamingCollides), MonadCheck (..))
import BNFC.Options.GlobalOptions (GlobalOptions)
import BNFC.Prelude
import BNFC.Types.Position
import Control.Monad.Extra (mapMaybeM)
import Data.Map qualified as Map
import Data.Set qualified as Set

checkLBNF
  :: Backend b
  => GlobalOptions
  -> BackendOptions b
  -> LBNF
  -> Check LBNF
checkLBNF = undefined

data LabelAndDefineRenamingConfig = LADRC
  { labelRule :: Rule
  , defineRule :: Rule
  , checkCollision :: Bool
  }

renameLabelsAndDefines :: LabelAndDefineRenamingConfig -> LBNF -> Check LBNF
renameLabelsAndDefines cfg lbnf = do
  labels <- labelsToRename
  defineds <- definedsToRename
  -- note: check post-fix collisions as well, after renames
  let afterRenaming = foldr (\(old, new) -> renameLabelAndDefine (wpThing old) new) lbnf labels
  pure $ foldr (\(old, new) -> renameLabelAndDefine (wpThing old) new) afterRenaming defineds
 where
  labels :: [WithPosition LabelName]
  labels = mapMaybe (extractLabel ordinary) (concatMap Map.elems (Map.elems (_lbnfParserRules lbnf)))
   where
    ordinary :: Label -> Maybe LabelName
    ordinary (LId n) = Just n
    ordinary _ = Nothing

  labelsMap :: Map LabelName Position
  labelsMap = Map.fromList (map (\wp -> (wpThing wp, wpPos wp)) labels)

  labelsToRename :: Check [(WithPosition LabelName, LabelName)]
  labelsToRename = do
    toRename <- (flip mapMaybeM) defineds $ \l -> do
      case runRule (labelRule cfg) ((toList . wpThing) l) of
        Unchanged -> pure $ Nothing
        -- Unsafe!
        Changed into -> pure $ Just (l, fromString into)
        Rejected -> (atPosition (wpPos l)) (fatalError (RejectedName l))
    checkCollisions toRename
    pure toRename
   where
    checkCollisions :: [(WithPosition LabelName, LabelName)] -> Check ()
    checkCollisions names =
      forM_ names $ \(orig, x) ->
        forM_ [labelsMap, definedsMap, Map.fromList (map (\(old, new) -> (new, wpPos old)) names)] $ \map ->
          case Map.lookup x map of
            Just pos -> fatalError (RenamingCollides orig (WithPosition pos x))
            Nothing -> pure ()

  defineds :: [WithPosition LabelName]
  defineds = mapMaybe (extractLabel defined) (concatMap Map.elems (Map.elems (_lbnfParserRules lbnf)))
   where
    defined :: Label -> Maybe LabelName
    defined (LDef n) = Just n
    defined _ = Nothing

  definedsToRename :: Check [(WithPosition LabelName, LabelName)]
  definedsToRename = do
    toRename <- (flip mapMaybeM) defineds $ \l -> do
      case runRule (defineRule cfg) ((toList . wpThing) l) of
        Unchanged -> pure $ Nothing
        -- Unsafe!
        Changed into -> pure $ Just (l, fromString into)
        Rejected -> (atPosition (wpPos l)) (fatalError (RejectedName l))
    checkCollisions toRename
    pure toRename
   where
    checkCollisions :: [(WithPosition LabelName, LabelName)] -> Check ()
    checkCollisions names =
      labelsToRename >>= \newLabels ->
        forM_ names $ \(orig, x) ->
          forM_
            [ Map.fromList (map (\(old, new) -> (new, wpPos old)) newLabels)
            , definedsMap
            , Map.fromList (map (\(old, new) -> (new, wpPos old)) names)
            ]
            $ \map ->
              case Map.lookup x map of
                Just pos -> fatalError (RenamingCollides orig (WithPosition pos x))
                Nothing -> pure ()

  definedsMap :: Map LabelName Position
  definedsMap = Map.fromList (map (\wp -> (wpThing wp, wpPos wp)) defineds)

  extractLabel
    :: (Label -> Maybe LabelName) -> WithPosition RuleLabel -> Maybe (WithPosition LabelName)
  extractLabel f = maybeWp . fmap (f . ruleLabel)

  maybeWp :: WithPosition (Maybe a) -> Maybe (WithPosition a)
  maybeWp wp = case wpThing wp of
    Nothing -> Nothing
    Just a -> Just wp {wpThing = a}

-- | Unconditionally changes the name of a label to a new name, for both
-- labels and defines. May overwrite names.
renameLabelAndDefine :: LabelName -> LabelName -> LBNF -> LBNF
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
  ifThen is | is == from = to
  ifThen is = is
