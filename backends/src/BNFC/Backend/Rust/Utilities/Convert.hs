module BNFC.Backend.Rust.Utilities.Convert where

import BNFC.CF
  ( ARHS
  , BaseCat (..)
  , BuiltinCat (..)
  , Cat
  , Cat' (..)
  , CatName
  , Exp (..)
  , Item' (..)
  , LBNF (..)
  , Label (..)
  , LabelName
  , Parameter (..)
  , TokenDef
  , isPosToken
  )
import BNFC.CF qualified as CF
import BNFC.Interface
import BNFC.Prelude
import BNFC.Types.Position (WithPosition (..))
import BNFC.Utils.Text qualified as T
import Data.Map qualified as Map
import Data.Text qualified as T

import BNFC.Backend.Rust.Options
import BNFC.Backend.Rust.Utilities.Abs
import BNFC.Backend.Rust.Utilities.StdLib
import BNFC.Backend.Rust.Utilities.Types

class Convert a b where
  convert :: RustConstraint c => a -> EnvReader c b

instance Convert CF.Type Type where
  convert = \case
    CF.ListType t -> Vec <$> convert t
    CF.BaseType b -> convert b

instance Convert BaseCat Type where
  convert = \case
    BuiltinCat b -> case b of
      BChar -> return . Primitive . Ident $ "char"
      BDouble -> asks $ Primitive . Ident . toText . floatRepr . envBackendOpts
      BInteger -> asks $ Primitive . Ident . toText . intRepr . envBackendOpts
      BString -> return . Compound . Ident $ strType
    IdentCat _ -> return . Compound . Ident $ "Ident"
    TokenCat t -> return . Compound . Ident . toText $ t
    BaseCat c -> return . Compound . Ident . toText $ c

instance Convert (Cat' BaseCat) Type where
  convert = \case
    Cat b -> convert b
    ListCat c -> Vec <$> convert c
    CoerceCat c _ -> return . Compound . Ident . toText $ c

instance Convert String1 Ident where
  convert = return . Ident . toText

instance Convert Parameter FunctionArg where
  convert (Parameter x t) = do
    ident <- convert x
    t' <- convert t
    return Arg {argIdent = ident, argType = t'}

instance Convert (LabelName, CF.Function) FunctionDef where
  convert (l, wf) = do
    let (CF.Function ps e t) = wf
    ident <- convert l
    args <- mapM convert ps
    ret <- convert t
    return
      $ FnDef
        { fnIdent = ident
        , fnArgs = args
        , fnRet = ret
        , fnBody = convertExp e
        }

convertExp :: Exp -> Text
convertExp = \case
  a@(App LCons _ _) -> vecMacro . convertListExp $ a
  App l _ es -> T.encircle (convertLabel l <> "(") ")" . T.intercalate ", " . fmap convertExp $ es
  Var x -> toText . paramName $ x
  LitInteger n -> toText n
  LitDouble d -> toText d
  LitChar c -> T.enclose "'" . toText $ c
  LitString s -> T.enclose "\"" . toText $ s
 where
  vecMacro = T.encircle "::std::vec![" "]" . T.intercalate ", "
  convertLabel :: Label -> Text
  convertLabel = \case
    LId l -> toText l
    LDef _ -> error "Cannot linearize label LDef"
    LWild -> error "Cannot linearize label LWild"
    LNil -> vecNil
    LSg -> vecSg
    LCons -> vecPush
  convertListExp :: Exp -> [Text]
  convertListExp = \case
    App LCons _ (e : (App LNil _ _) : []) -> [convertExp e]
    App LCons _ (e1 : (App LSg _ [e2]) : []) -> [convertExp e1, convertExp e2]
    App LCons _ (e1 : e2 : []) -> convertExp e1 : convertListExp e2
    _ -> error "invalid list"

instance Convert (String1, [(LabelName, [Cat])]) EnumDef where
  convert (name, rules) = do
    ident <- convert name
    let attrs = ["#[derive(Debug)]"]
        visibility = Pub
    variants <- mapM convert rules
    return
      Enum
        { enumIdent = ident
        , enumAttrs = attrs
        , enumVisibility = visibility
        , enumVariants = variants
        }

instance Convert Cat Field where
  convert c = do
    let attrs = []
        visibility = Private
    t <- convert c
    return
      Field
        { fieldAttrs = attrs
        , fieldVisibility = visibility
        , fieldType = case t of
            Compound _ -> Box t
            _ -> t
        }

instance Convert (LabelName, [Cat]) EnumVariant where
  convert (l, cs) = do
    ident <- convert l
    fields <- mapM convert cs
    return
      Variant
        { variantAttrs = []
        , variantIdent = ident
        , variantFields = FieldsUnnamed fields
        }

instance Convert (CatName, TokenDef) StructDef where
  convert (name, token) = do
    ident <- convert name
    let visibility = Pub
        attrs =
          if isPosToken token
            then ["#[derive(Debug)]"]
            else ["#[derive(Debug)]", "#[repr(transparent)]"]
        fields =
          if isPosToken token
            then posFields
            else FieldsUnnamed [field strType]
    return
      Struct
        { structIdent = ident
        , structAttrs = attrs
        , structVisibility = visibility
        , structFields = fields
        }
   where
    field t =
      Field
        { fieldVisibility = Pub
        , fieldAttrs = []
        , fieldType = Compound . Ident $ t
        }
    posFields = FieldsNamed [(Ident "pos", field posType), (Ident "value", field strType)]

-- tokenDefinitions :: forall b. RustConstraint b => BackendExec b Text
-- tokenDefinitions = do
--   tokens <- asks envLbnf <&> _lbnfTokenDefs <&> Map.toList
--   defs <- forM tokens $ \(label, token) ->
--     lin
--       $ Struct
--         { structIdent = Ident . toText $ label
--         , structAttrs =
--             if isPosToken (wpThing token)
--               then ["#[derive(Debug)]"]
--               else ["#[derive(Debug)]", "#[repr(transparent)]"]
--         , structFields = if isPosToken (wpThing token) then posFields else noPosFields
--         , structVisibility = Pub
--         }
--   return $ T.unparagraphs defs
--  where
--   field :: Text -> Field
--   field ty =
--     Field
--       { fieldVisibility = Pub
--       , fieldType = Compound . Ident $ ty
--       , fieldAttrs = []
--       }
--   posFields :: Fields
--   posFields = FieldsNamed [(Ident "pos", field posTy), (Ident "value", field strTy)]
--   noPosFields :: Fields
--   noPosFields = FieldsUnnamed [field strTy]

genRustAbs :: forall b. RustConstraint b => EnvReader b RustAbs
genRustAbs = do
  lbnf <- asks envLbnf
  structs <- mapM (convert . mapSnd wpThing) . Map.toList . _lbnfTokenDefs $ lbnf
  enums <- mapM convert . mapMaybe filterType . Map.toList . _lbnfASTRulesAP $ lbnf
  fns <- mapM (convert . mapSnd wpThing) . Map.toList . _lbnfFunctions $ lbnf
  -- TODO: Used builtins
  return
    RustAbs
      { absFunctions = fns
      , absEnums = enums
      , absStructs = structs
      }
 where
  filterType
    :: (CF.Type, (Map Label ([CF.Type], (Integer, WithPosition ARHS))))
    -> Maybe (String1, [(LabelName, [Cat])])
  filterType (t, m) = baseType t >>= baseCat <&> (,mapMaybe filterRule $ Map.toList m)
  filterRule :: (Label, ([CF.Type], (Integer, WithPosition ARHS))) -> Maybe (LabelName, [Cat])
  filterRule (l, (_, (_, wrhs))) = (,mapMaybe nTerminal $ wpThing wrhs) <$> lId l

baseCat :: BaseCat -> Maybe String1
baseCat (BaseCat s) = Just s
baseCat _ = Nothing

baseType :: CF.Type -> Maybe BaseCat
baseType (CF.BaseType b) = Just b
baseType _ = Nothing

lId :: Label -> Maybe LabelName
lId (LId l) = Just l
lId _ = Nothing

nTerminal :: Item' String1 -> Maybe Cat
nTerminal (NTerminal c) = Just c
nTerminal _ = Nothing
