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
import BNFC.Backend.Rust.State
import BNFC.Backend.Rust.Utilities.Abs
import BNFC.Backend.Rust.Utilities.LalrAbs
import BNFC.Backend.Rust.Utilities.StdLib
import BNFC.Backend.Rust.Utilities.Text
import BNFC.Backend.Rust.Utilities.Text qualified as T
import BNFC.Backend.Rust.Utilities.Types

class Convert a b where
  convert :: RustConstraint c => a -> EnvReader c b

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
    BDouble -> asks $ Ident . toText . floatRepr . envBackendOpts
    BInteger -> asks $ Ident . toText . intRepr . envBackendOpts
    BString -> return $ Ident strType

instance Convert BuiltinCat Type where
  convert = fmap Exact . convert

instance Convert BaseCat Type where
  convert = \case
    BuiltinCat b -> convert b
    IdentCat _ -> return . AbsType . Ident $ "Ident"
    TokenCat t -> return . AbsType . Ident . toText $ t
    BaseCat c -> return . AbsType . Ident . toText $ c

instance Convert (Cat' BaseCat) Type where
  convert = \case
    Cat b -> convert b
    ListCat c -> Vec <$> convert c
    CoerceCat c _ -> return . AbsType . Ident . toText $ c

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
        , fnBody = [convertExp e]
        , fnVis = Pub
        }

convertExp :: Exp -> Text
convertExp = \case
  a@(App LCons _ _) -> vecMacro . convertListExp $ a
  App l _ es ->
    T.encircle (convertLabel l <> "(") ")" . T.intercalate ", " . fmap convertExp $ es
  Var x -> toText . paramName $ x
  LitInteger n -> toText n
  LitDouble d -> toText d
  LitChar c -> T.enclose "'" . toText $ c
  LitString s -> T.enclose "\"" . toText $ s
 where
  vecMacro = T.encircle "::std::vec![" "]" . T.intercalate ", "
  convertLabel :: Label -> Text
  convertLabel = \case
    -- TODO: Är detta för fult? Eller ska vi byta andra ställen till variants:: oxå (typ impl-blocks)?
    LId l -> "variants::new" <> unescape (toText l)
    LDef def -> toText def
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
    impl <- convert (name, rules)
    let attrs = ["#[derive(Debug, Clone)]"]
        visibility = Pub
    variants <- mapM convert rules
    return
      Enum
        { enumIdent = ident
        , enumAttrs = attrs
        , enumVisibility = visibility
        , enumVariants = variants
        , enumImpl = impl
        , enumImplFors = implDisplay ident : []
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

instance Convert (String1, [(LabelName, [Cat])]) ImplBlock where
  convert (name, rules) = do
    ident :: Ident <- convert name
    fns <- mapM (convert . (ident,)) rules
    return $ ImplBlock fns

instance Convert (Ident, (LabelName, [Cat])) FunctionDef where
  convert (tyN, (l, cs)) = do
    varN :: Ident <- convert l
    fields <- mapM convert cs
    let names = map (\i -> "x" <> toText i) [1 :: Int ..]
    let namesMut = map (Ident . T.append "mut ") names
    let argsMut = zipWith Arg namesMut fields
    -- let args = zipWith Arg names fields
    let consName = Ident $ "new" <> unescape (toText varN)
    constrs <- forM (zip names fields) $ \(argIdent, argType) -> do
      case argType of
        AbsType _ -> return $ T.concat [boxNew, "(", argIdent, ")"]
        Vec _ -> return $ T.concat ["{", argIdent, ".reverse(); ", argIdent, "}"]
        _ -> return argIdent
    let app = if null constrs then "" else T.encircle "(" ")" $ T.intercalate ", " constrs
    let body = [i|#{toText tyN}::#{toText varN}#{app}|]

    return
      $ FnDef
        { fnIdent = consName
        , fnArgs = argsMut
        , fnRet = AbsType tyN
        , fnBody = [body]
        , fnVis = Pub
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
            AbsType _ -> Box t
            _ -> t
        }

implDisplay :: Ident -> (Ident, ImplForBlock)
implDisplay ty =
  ( Ident "std::fmt::Display"
  , ImplForBlock
      { implFor = ty
      , implForFns = [fmt]
      }
  )
 where
  fmt =
    FnDef
      { fnIdent = Ident "fmt"
      , fnArgs =
          [ Arg (Ident "self") (Borrow Self)
          , Arg (Ident "fmt") (BorrowMut (Exact (Ident "std::fmt::Formatter")))
          ]
      , fnRet = Exact (Ident "std::fmt::Result")
      , fnBody = "self.linearize(0, fmt)" : []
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
        , structImplFors = implDisplay ident : []
        }
   where
    field t =
      Field
        { fieldVisibility = Pub
        , fieldAttrs = []
        , fieldType = AbsType . Ident $ t
        }
    posFields = FieldsNamed [(Ident posFieldName, field posType), (Ident valFieldName, field strType)]

instance Convert (CatName, TokenDef) ImplBlock where
  convert (name, token) = do
    ident <- convert name
    -- This is cheating - we are saying that the type (usize, usize) is of the AbsType type "(usize, usize)"
    let ty = AbsType . Ident $ if isPosToken token then strAndPos else strType
    let name = Ident $ if isPosToken token then [i|(#{valFieldName}, #{posFieldName})|] else "val"
    let body = if isPosToken token then [i|Self { #{valFieldName}, #{posFieldName} }|] else "Self(val)"
    let constr =
          FnDef
            { fnIdent = Ident "new"
            , fnArgs = [Arg name ty]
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

genRustAbs :: forall b. RustConstraint b => EnvReader b RustAbs
genRustAbs = do
  lbnf <- asks envLbnf
  structs <- mapM (convert . mapSnd wpThing) . Map.toList . _lbnfTokenDefs $ lbnf
  enums <- mapM convert . mapMaybe filterType . Map.toList . _lbnfASTRulesAP $ lbnf
  -- impls <- mapM convert . mapMaybe filterType . Map.toList . _lbnfASTRulesAP $ lbnf
  -- tImpls <- mapM (convert . mapSnd wpThing) . Map.toList . _lbnfTokenDefs $ lbnf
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
        , catType = Ident $ "abs::" <> toText ident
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
        , callRhs = "abs::" <> idT <> "::new"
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
    mkCat :: forall b. RustConstraint b => Text -> Text -> EnvReader b LalrCategory
    mkCat tokenName tyName = do
      tn <- convert tokenName
      return
        LalrCategory
          { catName = Ident tokenName
          , catType = Ident tyName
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
    return
      LalrCategory
        { catName = lalrCatName cat -- include coercions
        , catType = lalrCatType cat -- not including coercions
        , clauses = clauses
        , public = isEntryPoint
        }

instance Convert (CF.Cat, (Label, CF.ARHS)) Clause where
  convert (cat, (label, rhs)) = do
    lhs :: [LhsItem] <- mapM convert rhs
    convert (cat, label, lhs)

instance Convert (CF.Cat, CF.Label, [LhsItem]) Clause where
  convert (_, CF.LWild, items) = return . CoerceClause $ items
  convert (cat, l, items) = return Clause {clauseLhs = items, callRhs = toCall, rhsExtras = []}
   where
    toCall = case l of
      (LId lname) -> asText (lalrCatType cat) <> "::new" <> toText lname
      (LDef defname) -> "abs::" <> toText defname
      LNil -> vecNil
      LSg -> vecSg
      LCons -> vecSnoc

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
      TokenCat t -> "abs::" <> toText t
      BaseCat c -> "abs::" <> toText c
    ListCat c -> toVecType . toText . lalrCatType $ c
    CoerceCat c _ -> toText . lalrCatType $ (Cat (BaseCat c))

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
    let get_precFn =
          FnDef
            { fnIdent = Ident "get_prec"
            , fnArgs = [Arg (Ident "self") (Borrow Self)]
            , fnRet = Exact (Ident "usize")
            , fnBody = ["0"]
            , fnVis = Private
            }
    let linFn =
          FnDef
            { fnIdent = Ident "linearize"
            , fnArgs =
                [ Arg (Ident "self") (Borrow Self)
                , Arg (Ident "prec") (Exact (Ident "usize"))
                , Arg (Ident "fmt") (BorrowMut (Exact (Ident "fmt::Formatter<'_>")))
                ]
            , fnRet = Exact (Ident "fmt::Result")
            , fnBody = ["write!(fmt, \"{}\", self)"]
            , fnVis = Private
            }
    return
      $ ImplForBlock
        { implFor = ident
        , implForFns = [get_precFn, linFn]
        }

instance Convert CF.TokenDefs [ImplForBlock] where
  convert = mapM convert . map (mapFst toText) . map (mapSnd wpThing) . Map.toList

instance Convert (Text, CF.TokenDef) ImplForBlock where
  convert (cat, tokenDef) =
    return
      ImplForBlock
        { implFor = Ident $ "abs::" <> cat
        , implForFns = [linearize]
        }
   where
    linearize =
      FnDef
        { fnIdent = Ident "linearize"
        , fnArgs =
            [ Arg (Ident "self") (Borrow Self)
            , Arg (Ident "prec") (Exact (Ident "usize"))
            , Arg (Ident "fmt") (BorrowMut (Exact (Ident "fmt::Formatter<'_>")))
            ]
        , fnVis = Private
        , fnRet = Exact (Ident "fmt::Result")
        , fnBody = [linBody]
        }
    linBody =
      if CF.isPosToken tokenDef
        then "write!(fmt, \"{}\", self.value)"
        else "write!(fmt, \"{}\", self.0)"

instance Convert CF.ASTRulesAP [ImplForBlock] where
  convert m = mapM convert nicely
   where
    nicely :: [(CF.Type, [LBNFClause])]
    nicely = map (mapSnd (map flatten)) unmapped

    flatten :: (CF.Label, ([CF.Type], (Integer, WithPosition CF.ARHS))) -> LBNFClause
    flatten (l, (ts, (i, wp))) = (l, ts, i, wpThing wp)

    unmapped :: [(CF.Type, [(CF.Label, ([CF.Type], (Integer, WithPosition CF.ARHS)))])]
    unmapped = Map.toList (Map.map Map.toList m)

type LBNFClause = (CF.Label, [CF.Type], Integer, CF.ARHS)

instance Convert (CF.Type, [LBNFClause]) ImplForBlock where
  convert (ty@(CF.ListType _), _) = do
    let get_precFn =
          FnDef
            { fnIdent = Ident "get_prec"
            , fnArgs = [Arg (Ident "self") (Borrow Self)]
            , fnRet = Exact (Ident "usize")
            , fnBody = ["0"]
            , fnVis = Private
            }
    let printFnBody =
          [ "for (idx, item) in self.iter().enumerate() {"
          , "    if idx == 0 {"
          , "        write!(fmt, \"[\")?;"
          , "    } else {"
          , "        write!(fmt, \", \")?;"
          , "    }"
          , "    item.linearize(0, fmt)?;"
          , "}"
          , "write!(fmt, \"]\")"
          ]
    let printFn =
          FnDef
            { fnIdent = Ident "linearize"
            , fnArgs =
                [ Arg (Ident "self") (Borrow Self)
                , Arg (Ident "prec") (Exact (Ident "usize"))
                , Arg (Ident "fmt") (BorrowMut (Exact (Ident "fmt::Formatter<'_>")))
                ]
            , fnRet = Exact (Ident "fmt::Result")
            , fnBody = printFnBody
            , fnVis = Private
            }

    leosTyp <- convert ty
    let typeName :: Type -> Ident = \case
          Exact t -> t
          AbsType t -> Ident $ "abs::" <> toText t
          Box t -> Ident $ boxType <> T.encircle "<" ">" (toText (typeName t))
          Vec t -> Ident $ vecType <> T.encircle "<" ">" (toText (typeName t))
    return ImplForBlock {implFor = typeName leosTyp, implForFns = [get_precFn, printFn]}
  convert (ty, ctrs) = do
    leosTyp <- convert ty
    let typeName :: Type -> Ident = \case
          Exact t -> t
          AbsType t -> Ident $ "abs::" <> toText t
          Box t -> Ident $ boxType <> T.encircle "<" ">" (toText (typeName t))
          Vec t -> Ident $ vecType <> T.encircle "<" ">" (toText (typeName t))

    (printClauses, precClauses) <-
      fmap (unzip . catMaybes) . mapM convert $ (map (typeName leosTyp,) ctrs)

    let precFnBody = ["match self {"] <> (map T.indent precClauses) <> ["}"]
    let get_precFn =
          FnDef
            { fnIdent = Ident "get_prec"
            , fnArgs = [Arg (Ident "self") (Borrow Self)]
            , fnRet = Exact (Ident "usize")
            , fnBody = precFnBody
            , fnVis = Private
            }

    let printFnBodyPre =
          [ "let this_prec = self.get_prec();"
          , "if this_prec < prec {"
          , "    write!(fmt, \"(\")?;"
          , "}"
          , "match self {"
          ]
    let printFnBodyPost =
          [ "}"
          , "if this_prec < prec {"
          , "    write!(fmt, \")\")?;"
          , "}"
          , "Ok(())"
          ]
    let printFnBody = printFnBodyPre <> concat (ffmap T.indent printClauses) <> printFnBodyPost
    let printFn =
          FnDef
            { fnIdent = Ident "linearize"
            , fnArgs =
                [ Arg (Ident "self") (Borrow Self)
                , Arg (Ident "prec") (Exact (Ident "usize"))
                , Arg (Ident "fmt") (BorrowMut (Exact (Ident "fmt::Formatter<'_>")))
                ]
            , fnRet = Exact (Ident "fmt::Result")
            , fnBody = printFnBody
            , fnVis = Private
            }

    return ImplForBlock {implFor = typeName leosTyp, implForFns = [get_precFn, printFn]}

instance Convert (Ident, LBNFClause) (Maybe ([Text], Text)) where
  convert (base, (label, tys, prec, arhs)) = do
    let printBody = "{todo!()}" :: Text
    let precArgs = if null tys then "" else "(..)" :: Text

    let escapeTemplate = T.replace "{" "{{" . T.replace "}" "}}"
    let rhsArgs = zip arhs (map (T.append "x" . toText) [1 :: Int ..])
    let argRhs = map snd $ filter (CF.isNTerminal . fst) rhsArgs
    let inArgsRhs = if null argRhs then "" else T.concat ["(", T.uncsvs argRhs, ")"]
    let halflines =
          rhsArgs <&> \(item, arg) ->
            case item of
              Terminal str -> let s = T.rawStringIfNeeded ((escapeTemplate . toText) str) in [i|write!(fmt, #{s})?;|]
              NTerminal cat -> [i|#{arg}.linearize(#{prec}, fmt)?;|] :: Text
    let lines = List.intersperse "write!(fmt, \" \")?;" halflines

    return $ CF.getLabelName label <&> pack <&> \name ->
      let print = [i|#{toText base}::#{name}#{inArgsRhs} => {|] : [] <> map T.indent lines <> ["}"]
          p = [i|#{toText base}::#{name}#{precArgs} => #{prec},|]
       in (print, p)
