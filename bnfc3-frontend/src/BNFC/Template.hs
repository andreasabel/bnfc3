{-# LANGUAGE TemplateHaskell #-}

module BNFC.Template where

import Control.Monad
import Language.Haskell.TH
import Prelude

createCommands :: String -> Name -> Name -> Q [Dec]
createCommands outName backendTargetName targetListName = do
  typeConstructor <-
    reify targetListName >>= \case
      (TyConI tc) -> return tc
      _ -> fail "Must be a type constructor"
  (ctx, constructors) <- case typeConstructor of
    (DataD ctx _name _tyVars _kind cs _derives) -> return (ctx, cs)
    _ -> fail "Must be a data constructor"
  let newConstructors = (flip map) constructors $ \case
        (NormalC name args) ->
          if null args
            then
              ( normalC
                  (mkName $ "C" ++ nameBase name)
                  [ pure
                      ( Bang NoSourceUnpackedness NoSourceStrictness
                      , AppT (ConT backendTargetName) (PromotedT name)
                      )
                  ]
              )
            else fail "Must have no args"
        _ -> fail "Must be normal constructor"
  dec <- dataD (pure []) (mkName outName) [] Nothing newConstructors []
  return [dec]

generateCommands :: Name -> Name -> Name -> Q Exp
generateCommands genCommandName combinatorName targetListName = do
  typeConstructor <-
    reify targetListName >>= \case
      (TyConI tc) -> return tc
      _ -> fail "Must be a type constructor"
  (ctx, constructors) <- case typeConstructor of
    (DataD ctx _name _tyVars _kind cs _derives) -> return (ctx, cs)
    _ -> fail "Must be a data constructor"
  (appl : toApply) <- forM constructors $ \case
    (NormalC name args) ->
      appE
        ((appTypeE (varE genCommandName) (promotedT name)))
        (conE (mkName ("C" ++ nameBase name)))
  return $ foldr (\lhs rhs -> InfixE (Just lhs) (VarE combinatorName) (Just rhs)) appl toApply
