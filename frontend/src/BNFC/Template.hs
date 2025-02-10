{-# LANGUAGE TemplateHaskell #-}

-- | Template Haskell-generators to create backend-specific repeating stuff
module BNFC.Template (createCommands, generateCommands, switchCommands) where

import Control.Monad
import Language.Haskell.TH
import Prelude

noBang :: Bang
noBang = Bang NoSourceUnpackedness NoSourceStrictness

toCName :: Name -> Name
toCName name = mkName $ "C" <> nameBase name

-- | Gets the type declaration of this name
getTyDec :: Name -> Q Dec
getTyDec name =
  reify name >>= \case
    (TyConI tc) -> return tc
    _ -> fail "Expected a type"

getCsData :: Dec -> Q [Con]
getCsData = \case
  (DataD _ _ _ _ cs _) -> return cs
  _ -> fail "Expected a 'data'"

getNoArgCName :: Con -> Q Name
getNoArgCName = \case
  (NormalC name []) -> return name
  (NormalC _ _) -> fail "Constructor may not have args"
  _ -> fail "Constructor must be normal"

createCommands :: String -> Name -> Name -> Q [Dec]
createCommands outName backendTargetName targetListName = do
  tcs <- getTyDec targetListName >>= getCsData >>= mapM getNoArgCName
  let cs = flip fmap tcs $ \name ->
        NormalC
          (toCName name)
          [
            ( noBang
            , AppT (ConT backendTargetName) (PromotedT name)
            )
          ]
  return . (: []) $ DataD [] (mkName outName) [] Nothing cs []

generateCommands :: Name -> Name -> Name -> Q Exp
generateCommands genCommandName combinatorName targetListName = do
  tcs <- getTyDec targetListName >>= getCsData >>= mapM getNoArgCName
  (appl : toApply) <- forM tcs $ \name ->
    appE
      (appTypeE (varE genCommandName) (promotedT name))
      (conE (toCName name))
  return $ foldr (\lhs rhs -> InfixE (Just lhs) (VarE combinatorName) (Just rhs)) appl toApply

switchCommands :: Name -> Name -> Name -> Q Exp
switchCommands switchOn backendOptsConsumer targetListName = do
  tcs <- getTyDec targetListName >>= getCsData >>= mapM getNoArgCName
  matches <- forM tcs $ \target -> do
    backendOpts <- newName "backendOpts"
    return
      $ Match
        (ConP (toCName target) [] [VarP backendOpts])
        (NormalB $ AppE (AppTypeE (VarE backendOptsConsumer) (PromotedT target)) (VarE backendOpts))
        []
  return $ CaseE (VarE switchOn) matches

-- switchCommands :: Name -> Name -> [Name] -> Name -> Maybe Name -> Q Exp
-- switchCommands switchOn run args targetListName conName = do
--   tcs <- getTyDec targetListName >>= getCsData >>= mapM getNoArgCName
--   matches <- forM tcs $ \target -> do
--     cn <- newName "backendOpts_"
--     -- let e = (AppE (AppTypeE (VarE run) (PromotedT target)) () ()))
--     let typeApp = AppTypeE (VarE run) (PromotedT target)
--         apply = foldl (\lhs rhs -> AppE lhs (VarE rhs))
--         body = case conName of
--           Just n -> AppE typeApp (AppE (apply (ConE n) args) (VarE cn))
--           Nothing -> AppE (apply typeApp args) (VarE cn) -- AppE (AppTypeE (VarE run) (PromotedT target)) (AppE es (VarE cn))
--           -- foldl1 (\lhs rhs -> AppE lhs (VarE rhs)) () args
--           -- let es = case envName of
--           --       Just n -> foldl (\lhs rhs -> AppE lhs (VarE rhs)) (ConE n) args
--           --       Nothing -> foldl1 (\lhs rhs -> AppE lhs (VarE rhs)) () args
--           --     e = AppE (AppTypeE (VarE run) (PromotedT target)) (AppE es (VarE cn))
--     return
--       $ Match
--         (ConP (toCName target) [] [VarP cn])
--         (NormalB body)
--         []

--   return $ CaseE (VarE switchOn) matches

-- switchCommands :: Name -> Name -> [Name] -> Name -> Q Exp
-- switchCommands switchOn run args targetListName = do
--   tcs <- getTyDec targetListName >>= getCsData >>= mapM getNoArgCName
--   matches <- forM tcs $ \target -> do
--     cn <- newName "c"
--     let e = (AppE (AppTypeE (VarE run) (PromotedT target)) (VarE cn))
--     let es = foldl (\lhs rhs -> AppE lhs (VarE rhs)) e args
--     return
--       $ Match
--         (ConP (toCName target) [] [VarP cn])
--         (NormalB es)
--         []

--   return $ CaseE (VarE switchOn) matches
