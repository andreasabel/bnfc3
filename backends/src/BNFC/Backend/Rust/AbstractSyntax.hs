{-# LANGUAGE QuasiQuotes #-}

module BNFC.Backend.Rust.AbstractSyntax where

import BNFC.Interface
import BNFC.Prelude hiding (enclose)
import BNFC.Utils.Text qualified as T
import Data.Text qualified as T

import BNFC.Backend.Rust.State
import BNFC.Backend.Rust.Utilities.Abs
import BNFC.Backend.Rust.Utilities.Convert
import BNFC.Backend.Rust.Utilities.Lin
import BNFC.Backend.Rust.Utilities.Mod
import BNFC.Backend.Rust.Utilities.Types

rustAbstractSyntax :: RustConstraint b => BackendExec b FileOutputs
rustAbstractSyntax = do
  -- abs <- asks envLbnf >>= genRustAbs
  defs <- definitions
  variants <- variantsMod
  let imports = modImport ModLexer
      contents = T.intercalate "\n\n" [imports, variants, "use variants::*;", defs]
  path <- modPath ModAbs
  return [FileContents path contents]

definitions :: RustConstraint b => BackendExec b Text
definitions = do
  abs <- gets rustAbs
  enums <- mapM lin . absEnums $ abs
  fns <- mapM lin . absFunctions $ abs
  return $ T.intercalate "\n\n" $ concat [enums, fns]

variantsMod :: RustConstraint b => BackendExec b Text
variantsMod = do
  enums <- gets (absEnums . rustAbs) -- <&> mapMaybe defEnum
  let imports = map ((T.encircle "    pub use super::" ";") . toText . enumIdent) enums
  return . T.unlines $ "pub mod variants {" : imports <> ["}"]

-- rustAbstractSyntax :: RustConstraint b => BackendExec b FileOutputs
-- rustAbstractSyntax = do
--   backendOpts <- asks envBackendOpts
--   abs <- asks $ lbnf2abs . envLbnf
--   let imports = modImport ModLexer
--   contents <- T.intercalate "\n\n" <$> sequence [imports, ast, defintions abs]
--   return [FileContents (modPath ModAbs) contents]

-- ast :: forall b. RustConstraint b => BackendExec b Text
-- ast = do
--   astRules <- asks $ _lbnfASTRulesAP . envLbnf
--   let cats = mapMaybe f . Map.toList $ astRules
--   z <- mapM x cats
--   defs <- mapM mapDefs z
--   return $ T.intercalate "\n\n" defs
--  where
--   -- return . pack . show $ z

--   f (BaseType b, r) = Just (linBaseCat @b b, fmap g $ Map.toList r)
--   f _ = Nothing
--   g (l, (_, (_, w))) = (l, mapMaybe h $ wpThing w)
--   h (NTerminal c) = Just $ c
--   h _ = Nothing
--   x (a, b) = do
--     q <- a
--     return (q, b)
--   mapDefs (name, [(_, cats)]) = linStruct name cats
--   mapDefs (name, variants) = linEnum name variants

-- -- mapDefs _ = return ""
-- fromLId (LId l) = toText l
-- fromLId l = error $ "Expected LId, got :" <> show l

-- defintions :: RustConstraint b => Abs -> BackendExec b Text
-- defintions =
--   fmap (T.intercalate "\n\n") . mapM (uncurry linFunction) . Map.toList . defineds

-- linVecMacro :: [Text] -> Text
-- linVecMacro = encircle "::std::vec![" "]" . T.intercalate ", "

-- linEnum :: forall b. RustConstraint b => Text -> [(Label, [Cat])] -> BackendExec b Text
-- linEnum name variants = do
--   vs <- T.intercalate "\n  " <$> mapM linVariant (mapMaybe f variants)
--   return
--     [__i|
--     \#[derive(Debug)]
--     pub enum #{name}{
--       #{vs}
--     }
--   |]
--  where
--   f (LId l, cs) = Just (packString1 l, cs)
--   f _ = Nothing
--   linVariant :: (Text, [Cat]) -> BackendExec b Text
--   linVariant (l, cs) = do
--     types <- T.intercalate ", " <$> mapM linCatBoxed cs
--     return [i|#{l}(#{types}),|]

-- linStruct :: RustConstraint b => Text -> [Cat] -> BackendExec b Text
-- linStruct name cats = do
--   -- name <- linBaseCat b
--   types <- T.intercalate ", " <$> mapM linCatBoxed cats
--   return
--     [__i|
--       \#[derive(Debug)]
--       pub struct #{name}(#{types});
--     |]

-- linFunction
--   :: forall b. RustConstraint b => LabelName -> (WithPosition Function) -> BackendExec b Text
-- linFunction l f = do
--   ps <- params
--   ret <- linType funType
--   return
--     [__i|
--     pub fn #{name}(#{ps}) -> #{ret} {
--       #{body}
--     }
--   |]
--  where
--   Function {funPars, funBody, funType} = wpThing f
--   name :: Text
--   name = toText l
--   mapParam :: Parameter -> BackendExec b Text
--   mapParam (Parameter x t) = linType t <&> separate ": " (packString1 x)
--   params :: BackendExec b Text
--   params = T.intercalate ", " <$> mapM mapParam funPars
--   body = linExp funBody
--   linLabel :: Label -> Text
--   linLabel = \case
--     LId l -> packString1 l
--     LDef _ -> error "Cannot linearize label LDef"
--     LWild -> error "Cannot linearize label LWild"
--     LNil -> "::std::vec::Vec::new"
--     LSg -> "(|x| ::std::vec![x])"
--     LCons -> "::std::vec::Vec::push"
--   linExp :: Exp -> Text
--   linExp = \case
--     a@(App LCons _ _) -> linVecMacro . linList $ a
--     App l _ es -> encircle (linLabel l <> "(") ")" . T.intercalate ", " . fmap linExp $ es
--     Var x -> toText . paramName $ x
--     LitInteger n -> toText n
--     LitDouble d -> toText d
--     LitChar c -> enclose "'" . toText $ c
--     LitString s -> enclose "\"" . toText $ s
--    where
--     linList :: Exp -> [Text]
--     linList = \case
--       App LCons _ (e : (App LNil _ _) : []) -> [linExp e]
--       App LCons _ (e1 : (App LSg _ [e2]) : []) -> [linExp e1, linExp e2]
--       App LCons _ (e1 : e2 : []) -> linExp e1 : linList e2
--       _ -> error "invalid list"
