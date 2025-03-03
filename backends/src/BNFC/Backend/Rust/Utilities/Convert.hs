{-# LANGUAGE QuasiQuotes #-}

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
import Data.List qualified as List
import Data.Map qualified as Map
import Data.Set qualified as Set
import Data.String.Interpolate (i)
import Data.Text qualified as T

import BNFC.Backend.Rust.Options
import BNFC.Backend.Rust.Utilities.Abs
import BNFC.Backend.Rust.Utilities.Constraint
import BNFC.Backend.Rust.Utilities.InitStateM
import BNFC.Backend.Rust.Utilities.LalrAbs
import BNFC.Backend.Rust.Utilities.Mod
import BNFC.Backend.Rust.Utilities.StdLib
import BNFC.Backend.Rust.Utilities.Text
import BNFC.Backend.Rust.Utilities.Text qualified as T

switchFlatAst
  :: RustConstraint b => (a -> InitStateM b c) -> (a -> InitStateM b c) -> a -> InitStateM b c
switchFlatAst f g a = asks (noFlatAst . envBackendOpts) >>= bool (f a) (g a)
{-# INLINE switchFlatAst #-}

switchFlatAstPure :: RustConstraint b => (a -> c) -> (a -> c) -> a -> InitStateM b c
switchFlatAstPure f g a = asks (noFlatAst . envBackendOpts) <&> bool (f a) (g a)
{-# INLINE switchFlatAstPure #-}

useFlatAst :: RustConstraint b => InitStateM b Bool
useFlatAst = asks $ not . noFlatAst . envBackendOpts

mapMAny :: (Monad m, Traversable t) => (a -> m (Bool, b)) -> t a -> m (Bool, t b)
mapMAny = fmap (any fst &&& fmap snd) `comp2` mapM

lifeTime :: LifeTime
lifeTime = "'a"

arenaArgName :: Ident
arenaArgName = Ident "arena"

arenaArgType :: Type
arenaArgType = Borrow (Exact $ Ident "bumpalo::Bump") $ Just lifeTime

arenaArg :: FunctionArg
arenaArg = arg arenaArgName arenaArgType

class Convert a b where
  convert :: RustConstraint c => a -> InitStateM c b

instance Convert CF.Type Type where
  convert = \case
    CF.ListType t -> Vec <$> convert t
    CF.BaseType b -> convert b

-- instance Convert BaseCat Ident where
--   convert = \case
--     BuiltinCat b -> case b of
--       BChar -> return . Ident $ "char"
--       BDouble -> asks $ Ident . toText . floatRepr . envBackendOpts
--       BInteger -> asks $ Ident . toText . intRepr . envBackendOpts
--       BString -> return . Ident $ strType
--     IdentCat _ -> return . Ident $ "Ident"
--     TokenCat t -> return . Ident . toText $ t
--     BaseCat c -> return . Ident . toText $ c

instance Convert BuiltinCat Ident where
  convert = \case
    BChar -> return $ Ident "char"
    BDouble -> Ident . toText . floatRepr <$> asks envBackendOpts
    BInteger -> Ident . toText . intRepr <$> asks envBackendOpts
    BString -> return $ Ident strType

instance Convert BuiltinCat Type where
  convert = fmap Exact . convert

instance Convert BaseCat Type where
  convert = \case
    BuiltinCat b -> convert b
    IdentCat _ -> return $ AbsType (Ident "Ident")
    TokenCat t -> return $ AbsType (Ident $ toText t)
    BaseCat c -> return $ AbsType (Ident $ toText c)

-- BaseCat c -> return $ AbsType (Ident $ toText c) []
-- BaseCat c -> AbsType (Ident $ toText c) . bool [] [LifeTime $ lifeTimeParam lifeTime] <$> useFlatAst
instance Convert (Cat' BaseCat) Type where
  convert = \case
    Cat b -> convert b
    ListCat c -> Vec <$> convert c
    -- CoerceCat c _ -> AbsType (Ident $ toText c) . bool [] [LifeTime $ lifeTimeParam lifeTime] <$> useFlatAst
    CoerceCat c _ -> return $ AbsType (Ident $ toText c)

instance Convert String1 Ident where
  convert = return . Ident . toText

instance Convert Parameter FunctionArg where
  convert (Parameter x t) = do
    ident <- convert x
    t' <- convert t
    return Arg {argIdent = ident, argType = t', argMut = False}

instance Convert (LabelName, CF.Function) FunctionDef where
  convert (l, wf) = do
    let (CF.Function ps e t) = wf
    ident <- convert l
    args <- mapM convert ps
    (body, useArena) <- convert e
    when useArena $ setUsesAlloc ident
    ret <- convert t
    return
      $ FnDef
        { fnIdent = ident
        , fnArgs = consIf useArena arenaArg args
        , fnRet = ret
        , fnBody = [body]
        , fnVis = Pub
        }

instance Convert Exp (Text, Bool) where
  convert = \case
    a@(App LCons _ _) -> bimap vecMacro or . unzip <$> convertListExp a
    App l _ es -> do
      (args, allocArgs) <- unzip <$> mapM convert es
      (fn, useAlloc) <- convertLabel l
      return
        ( T.append fn . T.parens . T.uncsvs $ consIf useAlloc (toText arenaArgName) args
        , useAlloc || or allocArgs
        )
    Var x -> return . (,False) . toText $ paramName x
    LitInteger n -> return . (,False) $ toText n
    LitDouble d -> return . (,False) $ toText d
    LitChar c -> return . (,False) . T.enclose "'" $ toText c
    LitString s -> return . (,False) . T.enclose "\"" $ toText s
   where
    vecMacro = T.encircle "::std::vec![" "]" . T.intercalate ", "
    convertLabel = \case
      LId l -> do
        let variant = toText l
            variantIdent = Ident variant
        enum <- getEnumIdent variantIdent
        useAlloc <- getUsesAlloc variantIdent
        let enumFn = maybe "UNKNOWN_ENUM_VARIANT" ((<> "::new" <> variant) . toText) enum
        return (enumFn, useAlloc)
      LDef def -> return (toText def, False)
      LWild -> error "Cannot linearize label LWild"
      LNil -> return (vecNil, False)
      LSg -> return (vecSg, False)
      LCons -> return (vecPush, False)
    convertListExp = \case
      App LCons _ (e : (App LNil _ _) : []) -> sequence [convert e]
      App LCons _ (e1 : (App LSg _ [e2]) : []) -> sequence [convert e1, convert e2]
      App LCons _ (e1 : e2 : []) -> liftM2 (:) (convert e1) (convertListExp e2)
      _ -> error "invalid list"

instance Convert (String1, [(LabelName, [Cat])]) EnumDef where
  convert (name, rules) = do
    ident <- convert name
    (gs, is, vs) <- unzip3 <$> mapM convert rules
    let attrs = ["#[derive(Debug, Clone)]"]
        visibility = Pub
        generics = Set.unions gs
        idents = Set.unions is
        (variants, variantIdents) = unzip vs
    setGenerics generics ident
    setInteriorTypes idents ident
    setEnumVariants ident variantIdents
    impl <- convert (name, rules)
    return
      Enum
        { enumIdent = ident
        , enumAttrs = attrs
        , enumVisibility = visibility
        , enumVariants = variants
        , enumImpl = impl
        , enumImplFors = [implDisplay ident]
        }

instance Convert (LabelName, [Cat]) (Set GenericParam, Set Ident, (EnumVariant, Ident)) where
  convert (label, cats) = do
    ident <- convert label
    (generics, idents, fields) <- unzip3 <$> mapM convert cats
    return
      ( Set.unions generics
      , Set.fromList $ catMaybes idents
      ,
        ( Variant
            { variantAttrs = []
            , variantIdent = ident
            , variantFields = FieldsUnnamed fields
            }
        , ident
        )
      )

instance Convert (String1, [(LabelName, [Cat])]) ImplBlock where
  convert (name, rules) = do
    fns <- mapM (convert . (Ident $ toText name,)) rules
    return $ ImplBlock fns

instance Convert (Ident, (LabelName, [Cat])) FunctionDef where
  convert = switchFlatAst flattened boxed
   where
    flattened (typeIdent, (label, cats)) = do
      varN :: Ident <- convert label
      types <- mapM convert cats
      let names = Ident . (T.append "x") . toText <$> [1 :: Int ..]
          argsMut = zipWith (Arg True) names types
          consName = Ident $ "new" <> unescape (toText varN)
          f (xs, useAlloc) (argIdent, argType) =
            case argType of
              AbsType _ -> (xs <> [T.concat [toText arenaArgName, ".alloc(", toText argIdent, ")"]], True)
              Vec _ -> (xs <> [T.concat ["{", toText argIdent, ".reverse(); ", toText argIdent, "}"]], useAlloc)
              _ -> (xs <> [toText argIdent], useAlloc)
          (constrs, useAlloc) = foldl f ([], False) $ zip names types
          app = T.nonNullMap T.parens $ T.uncsvs constrs
          body = [i|#{toText typeIdent}::#{toText varN}#{app}|]
      when useAlloc $ setUsesAlloc varN
      return
        $ FnDef
          { fnIdent = consName
          , fnArgs = consIf useAlloc arenaArg argsMut
          , fnRet = AbsType typeIdent
          , fnBody = [body]
          , fnVis = Pub
          }
    boxed (typeIdent, (label, cats)) = do
      varN :: Ident <- convert label
      fields <- mapM convert cats
      let names = Ident . (T.append "x") . toText <$> [1 :: Int ..]
          argsMut = zipWith (Arg True) names fields
          consName = Ident $ "new" <> unescape (toText varN)
          constrs =
            zip names fields <&> \(argIdent, argType) ->
              case argType of
                AbsType _ -> T.concat [boxNew, "(", toText argIdent, ")"]
                Vec _ -> T.concat ["{", toText argIdent, ".reverse(); ", toText argIdent, "}"]
                _ -> toText argIdent
          app = T.nonNullMap T.parens $ T.uncsvs constrs
          body = [i|#{toText typeIdent}::#{toText varN}#{app}|]
      return
        $ FnDef
          { fnIdent = consName
          , fnArgs = argsMut
          , fnRet = AbsType typeIdent
          , fnBody = [body]
          , fnVis = Pub
          }

hasGenerics :: Type -> Bool
hasGenerics = \case
  AbsType _ -> False
  Vec t -> hasGenerics t
  Box t -> hasGenerics t
  Borrow t l -> isJust l || hasGenerics t
  BorrowMut t l -> isJust l || hasGenerics t
  Exact _ -> False
  Self -> False

instance Convert Cat (Set GenericParam, Maybe Ident, Field) where
  convert c = do
    isFlat <- useFlatAst
    t <-
      convert c <&> \case
        t@AbsType {} -> if isFlat then Borrow t (Just lifeTime) else Box t
        t -> t
    let (generics, ident) = typeInfo t
    return
      ( generics
      , ident
      , Field
          { fieldAttrs = []
          , fieldVisibility = Private
          , fieldType = t
          }
      )

implDisplay :: Ident -> (Ident, ImplForBlock)
implDisplay ident =
  ( Ident "std::fmt::Display"
  , ImplForBlock
      { implFor = AbsType ident
      , implForFns = [fmt]
      , implForQualified = False
      }
  )
 where
  fmt =
    FnDef
      { fnIdent = Ident "fmt"
      , fnArgs =
          [ arg (Ident "self") (borrow Self)
          , arg (Ident "fmt") (borrowMut (Exact (Ident "std::fmt::Formatter")))
          ]
      , fnRet = Exact (Ident "std::fmt::Result")
      , fnBody = ["self.linearize(0, fmt)"]
      , fnVis = Private
      }

posFieldName :: Text
posFieldName = "pos"

valFieldName :: Text
valFieldName = "value"

instance Convert (CatName, TokenDef) StructDef where
  convert (name, token) = do
    ident <- convert name
    impl <- convert (name, token)
    let visibility = Pub
        attrs =
          if isPosToken token
            then ["#[derive(Debug, Clone)]"]
            else ["#[derive(Debug, Clone)]", "#[repr(transparent)]"]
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
        , structImpl = impl
        , structImplFors = [implDisplay ident]
        }
   where
    field t =
      Field
        { fieldVisibility = Pub
        , fieldAttrs = []
        , fieldType = AbsType (Ident t)
        }
    posFields = FieldsNamed [(Ident posFieldName, field posType), (Ident valFieldName, field strType)]

instance Convert (CatName, TokenDef) ImplBlock where
  convert (name, token) = do
    ident <- convert name
    -- This is cheating - we are saying that the type (usize, usize) is of the AbsType type "(usize, usize)"
    let ty = AbsType (Ident $ if isPosToken token then strAndPos else strType)
    let name = Ident $ if isPosToken token then [i|(#{valFieldName}, #{posFieldName})|] else "val"
    let body = if isPosToken token then [i|Self { #{valFieldName}, #{posFieldName} }|] else "Self(val)"
    let constr =
          FnDef
            { fnIdent = Ident "new"
            , fnArgs = [Arg False name ty]
            , fnBody = [body]
            , fnRet = AbsType ident
            , fnVis = Pub
            }
    return $ ImplBlock [constr]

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
--       , fieldType = AbsType . Ident $ ty
--       , fieldAttrs = []
--       }
--   posFields :: Fields
--   posFields = FieldsNamed [(Ident "pos", field posTy), (Ident "value", field strTy)]
--   noPosFields :: Fields
--   noPosFields = FieldsUnnamed [field strTy]

genRustAbs :: forall b. RustConstraint b => InitStateM b RustAbs
genRustAbs = do
  lbnf <- asks envLbnf
  structs <- mapM (convert . mapSnd wpThing) . Map.toList . _lbnfTokenDefs $ lbnf
  enums <-
    mapM convert . mapMaybe filterType . Map.toList . _lbnfASTRulesAP $ lbnf
  -- impls <- mapM convert . mapMaybe filterType . Map.toList . _lbnfASTRulesAP $ lbnf
  -- tImpls <- mapM (convert . mapSnd wpThing) . Map.toList . _lbnfTokenDefs $ lbnf
  fns <- mapM (convert . mapSnd wpThing) . Map.toList . _lbnfFunctions $ lbnf
  let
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

-- * Lalr

instance Convert CF.BuiltinCat BoundBuiltinCat where
  convert = \case
    CF.BChar -> return BoundChar
    CF.BDouble -> BoundDouble <$> asks (floatRepr . envBackendOpts)
    CF.BInteger -> BoundInteger <$> asks (intRepr . envBackendOpts)
    CF.BString -> return BoundString

instance Convert CF.UsedBuiltins (Set BoundBuiltinCat) where
  convert usedBuiltins = Set.fromList <$> mapM convert (Map.keys usedBuiltins)

instance Convert Text TokenRef where
  convert = return . TokenRef . rawStringIfNeeded

instance Convert CatName LalrCategory where
  convert name = do
    ident <- convert name
    clause <- convert name
    entrypts <- asks envLbnf <&> _lbnfEntryPoints
    let isEntry = or [Map.null entrypts, Map.member (Cat (TokenCat name)) entrypts]

    return
      LalrCategory
        { catName = ident
        , catType = AbsType ident
        , clauses = [clause]
        , public = isEntry
        }

instance Convert CatName Clause where
  convert name = do
    ident :: Ident <- convert name
    let idT = toText @Ident ident
    ref <- convert idT
    return
      Clause
        { clauseLhs = [CapturedToken ref]
        , callRhs = RhsNewFn ident Nothing
        , rhsExtras = []
        }

instance Convert CF.UsedBuiltins [LalrCategory] where
  convert = mapM convert . Map.keys

instance Convert CF.BuiltinCat LalrCategory where
  convert =
    ( \case
        CF.BChar -> mkCat "Char" "char"
        CF.BDouble -> mkCat "Double" =<< asks (pack . show . floatRepr . envBackendOpts)
        CF.BInteger -> mkCat "Integer" =<< asks (pack . show . intRepr . envBackendOpts)
        CF.BString -> mkCat "String" strType
    )
   where
    mkCat :: forall b. RustConstraint b => Text -> Text -> InitStateM b LalrCategory
    mkCat tokenName tyName = do
      tn <- convert tokenName
      return
        LalrCategory
          { catName = Ident tokenName
          , catType = Exact $ Ident tyName
          , clauses = [CoerceClause [CapturedToken tn]]
          , public = False
          }

-- CatName = String1
instance Convert String1 TokenRef where
  convert = convert . asText . fromString1

instance Convert CF.Keyword TokenRef where
  convert = convert . CF.theKeyword

instance Convert CF.Symbol TokenRef where
  convert = convert . CF.theSymbol

instance Convert (CF.Symbol, Text1) (TokenRef, Text) where
  convert (sym, text) = (,asText text) <$> convert sym

-- Note: Cannot use Map.map/Map.mapKeys due to monadic actions
instance Convert (Map CF.Symbol Text1) (Map TokenRef Text) where
  convert x = Map.fromList <$> mapM convert (Map.toList x)

instance Convert CF.Keyword (TokenRef, Text) where
  convert kw = (,"K" <> kwT) <$> convert kw
   where
    kwT = asText . fromString1 . CF.theKeyword $ kw

instance Convert CF.KeywordUses [(TokenRef, Text)] where
  convert = mapM convert . Map.keys

instance Convert CF.KeywordUses (Map TokenRef Text) where
  convert x = Map.fromList <$> convert x

instance Convert (CF.CatName, CF.TokenDef) (Text, CF.PositionToken) where
  convert (catName, tokenDef) = return (asText (fromString1 catName), CF.positionToken tokenDef)

instance Convert CF.TokenDefs (Map Text CF.PositionToken) where
  convert defs = Map.fromList <$> mapM convert (Map.toList (Map.map wpThing defs))

instance Convert CF.ASTRules [LalrCategory] where
  convert rules = mapM convert $ Map.toList (Map.map (map (mapSnd (CF.aruleRHS . wpThing)) . Map.toList) rules)

instance Convert (CF.Cat, [(CF.Label, CF.ARHS)]) LalrCategory where
  convert (cat, rules) = do
    clauses <- mapM (convert . (cat,)) rules
    isEntryPoint <- asks $ Map.member cat . _lbnfEntryPoints . envLbnf
    t <- convert cat
    return
      LalrCategory
        { catName = lalrCatName cat -- include coercions
        , catType = t -- not including coercions
        , clauses = clauses
        , public = isEntryPoint
        }

instance Convert (CF.Cat, (Label, CF.ARHS)) Clause where
  convert (cat, (label, rhs)) = do
    lhs :: [LhsItem] <- mapM convert rhs
    convert (cat, label, lhs)

instance Convert (CF.Cat, CF.Label, [LhsItem]) Clause where
  convert (_, CF.LWild, items) = return . CoerceClause $ items
  convert (cat, l, items) = do
    rhs <- toCall l
    return Clause {clauseLhs = items, callRhs = rhs, rhsExtras = []}
   where
    toCall = \case
      LId lname -> RhsNewFn (lalrCatType cat) . Just <$> convert lname
      LDef defname -> RhsDefFn <$> convert defname
      LNil -> return $ RhsOther vecNil
      LSg -> return $ RhsOther vecSg
      LCons -> return $ RhsOther vecSnoc
      LWild -> error "Unexpected Label LWild in creation of Clause"

lalrCatName :: Cat -> Ident
lalrCatName =
  Ident . \case
    Cat b -> case b of
      BuiltinCat b' -> case b' of
        BChar -> "Char"
        BDouble -> "Double"
        BInteger -> "Integer"
        BString -> "String"
      IdentCat _ -> "Ident"
      TokenCat t -> toText t
      BaseCat c -> toText c
    ListCat c -> T.append "List" . toText $ lalrCatName c
    CoerceCat c n -> toText c <> toText n

lalrCatType :: Cat -> Ident
lalrCatType =
  Ident . \case
    Cat b -> case b of
      BuiltinCat b' -> case b' of
        BChar -> "Char"
        BDouble -> "Double"
        BInteger -> "Integer"
        BString -> strType
      IdentCat _ -> "Ident"
      TokenCat t -> toText t
      BaseCat c -> toText c
    ListCat c -> toVecType . toText . lalrCatType $ c
    CoerceCat c _ -> toText . lalrCatType $ (Cat (BaseCat c))

linearizeFnName :: Text
linearizeFnName = "linearize"

linearizeFnArgPrec :: Text
linearizeFnArgPrec = "prec"

convertLinearizeFnDef :: Bool -> [Text] -> FunctionDef
convertLinearizeFnDef usePrec body =
  FnDef
    { fnIdent = Ident linearizeFnName
    , fnArgs =
        [ arg (Ident "self") (borrow Self)
        , arg (Ident $ if usePrec then linearizeFnArgPrec else "_") (Exact $ Ident "usize")
        , arg (Ident "fmt") (borrowMut . Exact $ Ident "fmt::Formatter<'_>")
        ]
    , fnRet = Exact $ Ident "fmt::Result"
    , fnBody = body
    , fnVis = Private
    }

getPrecFnName :: Text
getPrecFnName = "get_prec"

convertGetPrecFnDef :: [Text] -> FunctionDef
convertGetPrecFnDef body =
  FnDef
    { fnIdent = Ident getPrecFnName
    , fnArgs = [Arg False (Ident "self") (borrow Self)]
    , fnRet = Exact (Ident "usize")
    , fnBody = body
    , fnVis = Private
    }

instance Convert CF.AItem LhsItem where
  convert =
    \case
      (CF.Terminal sym) -> NonCapturedToken <$> convert sym
      (CF.NTerminal cat) -> return . LhsCat . lalrCatName $ cat

instance Convert CF.UsedBuiltins [ImplForBlock] where
  convert = mapM (convert . fst) . Map.toList

instance Convert BuiltinCat ImplForBlock where
  convert b = do
    ident <- case b of
      BString -> return $ Ident strType
      t -> convert t
    return
      $ ImplForBlock
        { implFor = Exact ident
        , implForFns = [convertLinearizeFnDef False ["write!(fmt, \"{}\", self)"]]
        , implForQualified = True
        }

instance Convert CF.TokenDefs [ImplForBlock] where
  convert = mapM convert . map (mapFst toText) . map (mapSnd wpThing) . Map.toList

instance Convert (Text, CF.TokenDef) ImplForBlock where
  convert (cat, tokenDef) =
    return
      ImplForBlock
        { implFor = AbsType (Ident cat)
        , implForFns = [convertLinearizeFnDef False [body]]
        , implForQualified = True
        }
   where
    body =
      if CF.isPosToken tokenDef
        then "write!(fmt, \"{}\", self.value)"
        else "write!(fmt, \"{}\", self.0)"

instance Convert CF.ASTRulesAP [ImplForBlock] where
  convert m = mapM convert nicely
   where
    nicely :: [(CF.Type, [LBNFClause])]
    nicely = map (mapSnd (mapMaybe flatten)) unmapped
    flatten :: (CF.Label, ([CF.Type], (Integer, WithPosition CF.ARHS))) -> Maybe LBNFClause
    flatten (LId l, (ts, (i, wp))) = Just (LId l, ts, i, wpThing wp)
    flatten _ = Nothing
    unmapped :: [(CF.Type, [(CF.Label, ([CF.Type], (Integer, WithPosition CF.ARHS)))])]
    unmapped = Map.toList (Map.map Map.toList m)

-- nicely :: [(CF.Type, [LBNFClause])]
-- nicely = map (mapSnd (map flatten)) unmapped
-- flatten :: (CF.Label, ([CF.Type], (Integer, WithPosition CF.ARHS))) -> LBNFClause
-- flatten (l, (ts, (i, wp))) = (l, ts, i, wpThing wp)
-- unmapped :: [(CF.Type, [(CF.Label, ([CF.Type], (Integer, WithPosition CF.ARHS)))])]
-- unmapped = Map.toList (Map.map Map.toList m)

type LBNFClause = (CF.Label, [CF.Type], Integer, CF.ARHS)

instance Convert (CF.Type, [LBNFClause]) ImplForBlock where
  convert (t'@(CF.ListType _), _) = do
    -- let typeName :: Type -> Ident = \case
    --       Exact t -> t
    --       AbsType t -> Ident $ "abs::" <> toText t
    --       Box t -> Ident $ boxType <> T.encircle "<" ">" (toText (typeName t))
    --       Vec t -> Ident $ vecType <> T.encircle "<" ">" (toText (typeName t))
    let body =
          [ "for (idx, item) in self.iter().enumerate() {"
          , T.indent "if idx == 0 {"
          , T.indentN 2 "write!(fmt, \"[\")?;"
          , T.indent "} else {"
          , T.indentN 2 "write!(fmt, \", \")?;"
          , T.indent "}"
          , T.indent "item.linearize(0, fmt)?;"
          , "}"
          , "write!(fmt, \"]\")"
          ]
    t <- convert t'
    return
      ImplForBlock
        { implFor = t
        , implForFns = [convertLinearizeFnDef False body]
        , implForQualified = True
        }
  convert (ty, ctrs) = do
    leosTyp <- convert ty
    let typeName :: Type -> Ident = \case
          Exact t -> t
          AbsType t -> Ident $ T.concat [modName ModAbs, "::", toText t]
          Box t -> Ident . toBoxType . toText $ typeName t
          Vec t -> Ident . toVecType . toText $ typeName t

    (printClauses, precClauses) <-
      fmap (unzip . catMaybes) $ mapM (convert . (typeName leosTyp,)) ctrs

    let getPrecFn = convertGetPrecFnDef $ "match self {" : (T.indent <$> precClauses) <> ["}"]

    let linearizeFnDefBodyPre =
          [ "let this_prec = self.get_prec();"
          , T.concat ["if this_prec < ", linearizeFnArgPrec, " {"]
          , T.indent "write!(fmt, \"(\")?;"
          , "}"
          , "match self {"
          ]
    let linearizeFnDefBodyPost =
          [ "}"
          , T.concat ["if this_prec < ", linearizeFnArgPrec, " {"]
          , T.indent "write!(fmt, \")\")?;"
          , "}"
          , "Ok(())"
          ]
    let linearizeFnDefBody = linearizeFnDefBodyPre <> concat (ffmap T.indent printClauses) <> linearizeFnDefBodyPost
    let linearizeFnDef = convertLinearizeFnDef True linearizeFnDefBody
    t <- convert ty
    return
      ImplForBlock
        { implFor = t
        , implForFns = [getPrecFn, linearizeFnDef]
        , implForQualified = True
        }

instance Convert (Ident, LBNFClause) (Maybe ([Text], Text)) where
  convert (base, (label, tys, prec, arhs)) = do
    let precArgs = if null tys then "" else "(..)" :: Text

    let escapeTemplate = T.replace "{" "{{" . T.replace "}" "}}"
    let rhsArgs = zip arhs (map (T.append "x" . toText) [1 :: Int ..])
    let argRhs = map snd $ filter (CF.isNTerminal . fst) rhsArgs
    let inArgsRhs = if null argRhs then "" else T.concat ["(", T.uncsvs argRhs, ")"]
    let halflines =
          rhsArgs <&> \(item, arg) ->
            case item of
              Terminal str -> let s = T.rawStringIfNeeded ((escapeTemplate . toText) str) in [i|write!(fmt, #{s})?;|]
              NTerminal _ -> [i|#{arg}.linearize(#{prec}, fmt)?;|] :: Text
    let lines = List.intersperse "write!(fmt, \" \")?;" halflines

    return
      $ CF.getLabelName label
      <&> pack
      <&> \name ->
        let print = [i|#{toText base}::#{name}#{inArgsRhs} => {|] : [] <> map T.indent lines <> ["}"]
            p = [i|#{toText base}::#{name}#{precArgs} => #{prec},|]
         in (print, p)
