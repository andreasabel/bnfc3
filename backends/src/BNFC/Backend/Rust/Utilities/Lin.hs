{-# LANGUAGE QuasiQuotes #-}
-- {-# LANGUAGE IncoherentInstances #-}
{-# LANGUAGE UndecidableInstances #-}

module BNFC.Backend.Rust.Utilities.Lin
  ( Linearize (..)
  , LinearizeMaybe (..)
  , LinearizeConcat (..)
  , linP
  , linL
  , linC
  , Linearizable (..)
  ) where

import BNFC.CF qualified as CF
import BNFC.Interface
import BNFC.Prelude
import BNFC.Utils.Text qualified as T
import Data.List qualified as List
import Data.Map qualified as Map
import Data.Set qualified as Set
import Data.String.Interpolate (i)
import Data.Text qualified as T

import BNFC.Backend.Rust.State
import BNFC.Backend.Rust.Utilities.Abs
import BNFC.Backend.Rust.Utilities.Constraint
import BNFC.Backend.Rust.Utilities.Dependency
import BNFC.Backend.Rust.Utilities.LalrAbs
import BNFC.Backend.Rust.Utilities.Mod
import BNFC.Backend.Rust.Utilities.StdLib
import BNFC.Backend.Rust.Utilities.Text (rawStringIfNeeded)
import BNFC.Backend.Rust.Utilities.Text qualified as T

-- getNonEmpty :: Text -> Maybe Text
-- getNonEmpty x = if T.null x then Nothing else Just x

-- switchFlatAst :: RustConstraint b => BackendExec b Text -> BackendExec b Text -> BackendExec b Text
-- switchFlatAst = (asks (noFlatAst . envBackendOpts) >>=) `comp2` bool
-- {-# INLINE switchFlatAst #-}

class Linearize a where
  lin :: RustConstraint b => a -> BackendExec b Text

class LinearizeMaybe a where
  linMaybe :: RustConstraint b => a -> BackendExec b (Maybe Text)

linMaybeWith
  :: (LinearizeMaybe a, RustConstraint b) => (Maybe Text -> Text) -> a -> BackendExec b Text
linMaybeWith f = fmap f . linMaybe
{-# INLINE linMaybeWith #-}

linMaybeMap :: (LinearizeMaybe a, RustConstraint b) => (Text -> Text) -> a -> BackendExec b Text
linMaybeMap f = fmap (T.maybe f) . linMaybe
{-# INLINE linMaybeMap #-}

class LinearizeConcat f where
  linConcat :: (Linearize a, RustConstraint b) => (f Text -> Text) -> f a -> BackendExec b Text

instance Traversable f => LinearizeConcat f where
  linConcat f = fmap f . mapM lin
  {-# INLINE linConcat #-}

liftLin2
  :: (Linearize a, Linearize c, RustConstraint b)
  => (Text -> Text -> Text) -> a -> c -> BackendExec b Text
liftLin2 f a c = liftM2 f (lin a) (lin c)

linP :: (Linearize a, RustConstraint b) => [a] -> BackendExec b Text
linP = linConcat T.unparagraphs
{-# INLINE linP #-}

linL :: (Linearize a, RustConstraint b) => [a] -> BackendExec b Text
linL = linConcat T.unlines
{-# INLINE linL #-}

linC :: (Linearize a, RustConstraint b) => [a] -> BackendExec b Text
linC = linConcat T.concat
{-# INLINE linC #-}

linI :: (Linearize a, RustConstraint b) => [a] -> BackendExec b Text
linI items = mapM lin items <&> map T.indent <&> T.unlines
{-# INLINE linI #-}

data Linearizable = forall a. Linearize a => Lin a

instance Linearize Linearizable where
  lin (Lin l) = lin l
  {-# INLINE lin #-}

instance Linearize Ident where
  lin = return . toText
  {-# INLINE lin #-}

instance Linearize Text where
  lin = return
  {-# INLINE lin #-}

instance Linearize a => LinearizeMaybe (Maybe a) where
  linMaybe = sequence . fmap lin

instance LinearizeMaybe [Attribute] where
  linMaybe attrs = do
    as <- mapM lin attrs
    return $ if null as then Nothing else Just . T.unlines $ as

-- linBorrow (Ident "T") (Just "'a") == "&'a T"
-- linBorrow (Ident "T") Nothing     == "&T"
linBorrow :: Text -> Maybe LifeTime -> Text
linBorrow ident = T.encircle "&" ident . T.maybe T.spacer

-- linBorrowMut (Ident "T") (Just "'a") == "&'a mut T"
-- linBorrowMut (Ident "T") Nothing     == "&mut T"
linBorrowMut :: Text -> Maybe LifeTime -> Text
linBorrowMut ident = T.encircle "&" ("mut " <> ident) . T.maybe T.spacer

instance Linearize Type where
  lin = \case
    Exact t -> lin t
    Box t -> toBoxType <$> lin t
    -- AbsType t gs -> liftM2 T.append (lin t) (linGenericsNoBounds gs)
    AbsType t ->
      getGenerics t >>= liftM2 T.append (lin t) . linGenericsNoBounds
    -- AbsType t -> lin t
    -- AbsGeneric t gs -> liftM2 T.append (lin t) (linGenericsNoBounds gs)
    Vec t -> toVecType <$> lin t
    Borrow t l -> liftM2 linBorrow (lin t) (linMaybe l)
    BorrowMut t l -> liftM2 linBorrowMut (lin t) (linMaybe l)
    Self -> return "Self"

-- instance Linearize (Set GenericParam, Type) where
--   lin (gs, t) = case t of
--     Exact t -> lin t
--     Box t -> toBoxType <$> lin t
--     -- AbsType t gs -> liftM2 T.append (lin t) (linGenericsNoBounds gs)
--     AbsType t ->
--       liftM2 T.append (lin t) . linGenericsNoBounds $ gs
--     -- AbsType t -> lin t
--     -- AbsGeneric t gs -> liftM2 T.append (lin t) (linGenericsNoBounds gs)
--     Vec t -> toVecType <$> lin t
--     Borrow t l -> liftM2 linBorrow (lin t) (linMaybe l)
--     BorrowMut t l -> liftM2 linBorrowMut (lin t) (linMaybe l)
--     Self -> return "Self"

linTypeQualified :: RustConstraint b => Type -> BackendExec b Text
linTypeQualified = \case
  Exact t -> lin t
  -- AbsType t -> T.append (modName ModAbs <> "::") <$> lin t
  t@AbsType {} -> T.append (modName ModAbs <> "::") <$> lin t
  -- t@AbsGeneric {} -> T.append (modName ModAbs <> "::") <$> lin t
  Box t -> toBoxType <$> linTypeQualified t
  Vec t -> toVecType <$> linTypeQualified t
  Borrow t l -> liftM2 linBorrow (linTypeQualified t) (linMaybe l)
  BorrowMut t l -> liftM2 linBorrowMut (linTypeQualified t) (linMaybe l)
  Self -> return "Self"

instance LinearizeMaybe Visibility where
  linMaybe =
    return . \case
      Pub -> Just "pub"
      PubSuper -> Just "pub(super)"
      PubCrate -> Just "pub(crate)"
      Private -> Nothing

instance Linearize Fields where
  lin :: forall b. RustConstraint b => Fields -> BackendExec b Text
  lin = \case
    FieldsUnit -> return ""
    FieldsUnnamed fs -> do
      fields <- mapM (linField Nothing) fs
      return $ case fields of
        [] -> ""
        -- [f] -> T.concat ["(", f, ");"]
        fs -> T.parens $ T.uncsvs fs
    FieldsNamed fs -> do
      fields <- mapM (uncurry linField . mapFst Just) fs
      return $ case fields of
        [] -> ""
        fs -> T.encircle " {\n" "}" . T.concat . fmap (T.encircle (T.indent "") ",\n") $ fs
   where
    linField :: Maybe Ident -> Field -> BackendExec b Text
    linField i f = do
      attrs <- fmap T.fromMaybe . linMaybe . fieldAttrs $ f
      vis <- fmap (T.maybe T.spacer) . linMaybe . fieldVisibility $ f
      let ident = T.fromMaybe . fmap ((<> ": ") . toText) $ i -- maybe (return "") (fmap (<> ": ") . lin) i
      t <- lin . fieldType $ f
      return $ T.concat [attrs, vis, ident, t]

instance Linearize Definition where
  lin = \case
    DefStruct s -> lin s
    DefEnum e -> lin e
    DefFunction f -> lin f

instance Linearize StructDef where
  lin s = do
    attrs <- linMaybeWith T.fromMaybe $ structAttrs s
    vis <- linMaybeMap T.spacer $ structVisibility s
    ident <- lin $ structIdent s
    generics <- lin =<< getGenerics (structIdent s)
    fields <- lin $ structFields s
    impl <- lin . (structIdent s,) $ structImpl s
    tImpls <- mapM lin $ structImplFors s
    let semicolon = if isTupleStruct s then ";" else ""
        struct = T.concat [attrs, vis, "struct ", ident, generics, fields, semicolon]
    linP $ [struct, impl] <> tImpls

tIdent :: Type -> Maybe Ident
tIdent = \case
  AbsType t -> Just t
  Vec t -> tIdent t
  Box t -> tIdent t
  Borrow t _ -> tIdent t
  BorrowMut t _ -> tIdent t
  _ -> Nothing
instance Linearize EnumDef where
  lin e = do
    attrs <- linMaybeWith T.fromMaybe $ enumAttrs e
    vis <- linMaybeMap T.spacer $ enumVisibility e
    -- generics <- lin $ enumGenerics e
    -- let fields = concat . mapMaybe (fieldsToList . variantFields) $ enumVariants e
    -- generics <- fmap Set.unions . mapM getGenerics . mapMaybe (tIdent . fieldType) $ fields
    generics <- getGenerics $ enumIdent e
    -- generics <- liftM2 Set.union (getGenerics $ enumIdent e) (return variantsGenerics)
    -- setGenerics' generics (enumIdent e)
    gs <- lin generics
    ident <- lin $ enumIdent e
    variants <- linConcat (T.concat . fmap (T.indent . (<> "\n"))) $ enumVariants e
    impl <- lin (AbsType (enumIdent e), generics, enumImpl e)
    tImpls <- mapM lin $ enumImplFors e
    let enum = T.concat [attrs, vis, "enum ", ident, gs, " {\n", variants, "}"]
    linP $ [enum, impl] <> tImpls

instance Linearize EnumVariant where
  lin v =
    ((<> ",") . T.concat)
      <$> sequence [linMaybeWith T.fromMaybe $ variantAttrs v, lin $ variantIdent v, lin $ variantFields v]

instance Linearize LifeTimeParam where
  lin (LifeTimeParam ident bs) = T.append ident <$> T.nonNullMap (T.append ": ") . T.intercalate " + " <$> mapM lin bs

instance Linearize TypeParam where
  lin (TypeParam i bs) = liftM2 T.append (lin i) $ T.nonNullMap (T.append ": ") . T.intercalate " + " <$> mapM lin bs

instance Linearize TypeParamBound where
  lin = \case
    TraitBound i -> lin i
    LifeTimeBound l -> return l

instance Linearize GenericParam where
  lin = \case
    LifeTime l -> lin l
    Type t -> lin t

instance Linearize [GenericParam] where
  lin [] = return ""
  lin gs = T.encircle "<" ">" . T.uncsvs <$> mapM lin gs

instance Linearize (Set GenericParam) where
  lin = lin . Set.toList
  {-# INLINE lin #-}

linGenericsNoBounds :: RustConstraint b => Set GenericParam -> BackendExec b Text
linGenericsNoBounds = lin @(Set GenericParam) . Set.map genericParamRemoveBound

-- Linearize function definition with generic parameters
instance Linearize (Set GenericParam, FunctionDef) where
  lin (gs, f) = do
    ident <- lin $ fnIdent f
    generics <- lin gs
    args <- linConcat T.uncsvs $ fnArgs f
    ret <- lin $ fnRet f
    vis <- linMaybeMap T.spacer $ fnVis f
    let firstLine = T.concat [vis, "fn ", ident, generics, "(", args, ") -> ", ret, " {"]
        body = T.unlines . fmap T.indent $ fnBody f
    return . T.concat $ [firstLine, "\n", body, "}"]

collectArgGenerics :: RustConstraint b => [FunctionArg] -> BackendExec b (Set GenericParam)
collectArgGenerics = fmap Set.unions . mapM getGenerics . mapMaybe (absType . argType)

-- Linearize function definition without generic parameters
instance Linearize FunctionDef where
  lin f = do
    ident <- lin $ fnIdent f
    args <- linConcat T.uncsvs $ fnArgs f
    ret <- lin $ fnRet f
    vis <- linMaybeMap T.spacer $ fnVis f
    let firstLine = T.concat [vis, "fn ", ident, "(", args, ") -> ", ret, " {"]
        body = T.unlines . fmap T.indent $ fnBody f
    return . T.concat $ [firstLine, "\n", body, "}"]

instance Linearize FunctionArg where
  lin (Arg m i t) = case t of
    Self | not m -> return "self"
    Borrow Self l | not m -> return $ linBorrow "self" l
    BorrowMut Self l | not m -> return $ linBorrowMut "self" l
    _ -> do
      ident <- lin i
      t' <- lin t
      let mut = if m then "mut " else ""
      return $ T.concat [mut, ident, ": ", t']

-- instance LinearizeMaybe (Ident, ImplBlocks) where
--   linMaybe (ident, blocks) = do
--     impl <- linMaybe . (ident,) . generalImpl $ blocks
--     implTraits <- mapM (linMaybe . (ident,)) . traitImpls $ blocks
--     return $ case (impl, implTraits) of
--       (Just a, Just b) -> Just $ T.unparagraphs [a, b]
--       (Just a, _) -> Just a
--       (_, Just a) -> Just a
--       _ -> Nothing

-- instance Linearize (Ident, ImplBlocks) where
--   lin (ident, blocks) =
--     T.unparagraphs . sequence
--       $ (maybe [] (: []) (linearize . (ident,) <$> generalImpl blocks))
--         <> linearize . (ident,)
--         <$> traitImpls blocks

instance LinearizeMaybe (Ident, Maybe ImplBlock) where
  linMaybe (_, Nothing) = return Nothing
  linMaybe (ident, Just block) = Just <$> lin (ident, block)

instance Linearize (Type, Set GenericParam, ImplBlock) where
  lin (implIdent, gs, ImplBlock {implFns}) = do
    ident <- lin implIdent
    fns <- linP $ toList implFns
    generics <- lin $ gs
    let fns' = T.unlines . fmap (T.nonNullMap T.indent) $ T.lines fns
    return $ T.concat ["impl", generics, " ", ident, " {\n", fns', "}"]

instance Linearize (Ident, ImplBlock) where
  lin (implIdent, ImplBlock {implFns}) = do
    ident <- lin implIdent
    fns <- linP $ toList implFns
    gs <- getGenerics implIdent
    generics <- lin gs
    genericsNoBounds <- linGenericsNoBounds gs
    let fns' = T.unlines . fmap (T.nonNullMap T.indent) $ T.lines fns
    return $ T.concat ["impl", generics, " ", ident, genericsNoBounds, " {\n", fns', "}"]

instance Linearize (Ident, ImplForBlock) where
  lin (implIdent, ImplForBlock {implFor, implForFns, implForQualified}) = do
    for <- if implForQualified then linTypeQualified implFor else lin implFor
    ident <- lin implIdent
    gs <- fmap (fromMaybe Set.empty) . sequence . fmap getGenerics . snd $ typeInfo implFor
    generics <- lin gs
    fns <- linP $ toList implForFns
    let fns' = T.unlines . fmap (T.nonNullMap T.indent) $ T.lines fns
    return $ T.concat ["impl", generics, " ", ident, " for ", for, " {\n", fns', "}"]

instance Linearize [StructDef] where
  lin = fmap T.unparagraphs . mapM lin

instance Linearize [EnumDef] where
  lin = fmap T.unparagraphs . mapM lin

instance Linearize [FunctionDef] where
  lin = fmap T.unparagraphs . mapM lin

instance LinearizeMaybe [FunctionDef] where
  linMaybe [] = return Nothing
  linMaybe fs = Just <$> lin fs

instance Linearize BoundBuiltinCat where
  lin cat = return $ case cat of
    BoundChar -> [i|"Char" => lexer::Token::Char(<char>),|]
    BoundDouble repr -> [i|"Double" => lexer::Token::Double(<#{show repr}>),|]
    BoundInteger repr -> [i|"Integer" => lexer::Token::Integer(<#{show repr}>),|]
    BoundString -> [i|"String" => lexer::Token::String(<#{strType}>),|]

instance Linearize TokenRef where
  lin = return . asText

instance Linearize (TokenRef, Text) where
  lin (ref, name) = return $ [i|#{asText ref} => lexer::Token::#{name},|]

instance Linearize (Text, CF.PositionToken) where
  lin (name, pos) = return $ [i|#{rawStringIfNeeded name} => lexer::Token::T#{name}(#{contained}),|]
   where
    contained = case pos of
      CF.NoPositionToken -> T.concat ["<", strType, ">"]
      CF.PositionToken -> "<(::std::string::String, std::ops::Range<usize>)>" :: Text

instance Linearize LalrCategory where
  lin LalrCategory {catName, catType, clauses, public} = do
    let pub :: Text = if public then "pub " else ""
    n <- lin catName
    t <- linTypeQualified catType
    cl <- mapM lin clauses
    let pre = T.concat [pub, n, ": ", t, " = "] -- pub Exp: abs::Exp =
    return $ case cl of
      [one] -> T.concat [pre, one, ";"]
      cs ->
        let body = (<> ",") . T.indent <$> cs
         in T.unlines $ [pre, "{"] <> body <> ["}"]

instance Linearize CallRhs where
  lin =
    return . \case
      RhsNewFn enumOrStruct variant -> T.concat [modName ModAbs, "::", toText enumOrStruct, "::new", maybe "" toText variant]
      RhsDefFn ident -> T.concat [modName ModAbs, "::", toText ident]
      RhsOther rhs -> rhs

instance Linearize Clause where
  lin (CoerceClause items) = do
    let allArgs = all (not . isNonCapture) items
    T.unwords <$> mapM lin (map (allArgs,) items)
  lin Clause {clauseLhs, callRhs, rhsExtras} = do
    let noArgs = all isNonCapture clauseLhs
    let allArgs = all (not . isNonCapture) clauseLhs
    let args = if noArgs then "" else ("<>" :: Text)
    lhs <- T.unwords <$> mapM (lin . (allArgs,)) clauseLhs
    useArena <- case callRhs of
      RhsNewFn _ (Just ident) -> getUsesAlloc ident
      RhsDefFn ident -> getUsesAlloc ident
      _ -> return False
    rhs <- lin callRhs
    preArgs <- T.concat . fmap (<> ", ") <$> mapM lin (consIf useArena (Ident "arena") rhsExtras)
    return [i|#{lhs} => #{rhs}(#{preArgs}#{args})|]

isNonCapture :: LhsItem -> Bool
isNonCapture (NonCapturedToken _) = True
isNonCapture _ = False

instance Linearize LhsItem where
  lin = lin . (False,)

instance Linearize (Bool, LhsItem) where
  lin (implicit, token) =
    ( \case
        (CapturedToken name) -> capture <$> lin name
        (NonCapturedToken name) -> lin name
        (LhsCat ident) -> capture <$> lin ident
    )
      token
   where
    capture = if implicit then id else T.encircle "<" ">"

instance Linearize ParserBinding where
  lin ParserBinding {symbolsAndKeywords, builtinTokens, customTokens} = do
    symKws <- mapM lin (Map.toList symbolsAndKeywords)
    builtins <- mapM lin (Set.toList builtinTokens)
    tokens <- mapM lin (Map.toList customTokens)
    let content =
          T.concatParagraphs
            $ T.indentN 2
            <$$> [ ("// Symbols and keywords" : symKws)
                 , ("// Builtin tokens" : builtins)
                 , ("// Text tokens" : tokens)
                 ]
    return
      $ T.unlines
        [ "extern {"
        , T.indent "type Location = ();"
        , T.indent "type Error = lexer::Error;"
        , ""
        , T.indent "enum lexer::Token {"
        , content
        , T.indent "}"
        , "}"
        ]

instance Linearize Lalrpop where
  lin Lalrpop {lalrImports, lalrVars, lalrCategories, lalrParserBinding} = do
    useArena <- gets rustUsesAlloc <&> not . Set.null
    vars <- forM lalrVars $ \(ident, ty) ->
      liftLin2 (T.separate ":") ident ty
    -- do
    -- i <- lin ident
    -- t <- lin ty
    -- return $ T.concat [i, ": ", t]
    let imports = T.unlines $ consIf useArena "use bumpalo;" lalrImports
        args = consIf useArena "arena: &'a bumpalo::Bump" vars
        lifTime = if useArena then "<'a>" else ""
        gArgs = T.parens <$?> T.uncsvs args
    cats <- linP lalrCategories
    bind <- lin lalrParserBinding

    return
      . T.unparagraphs
      $ [ imports
        , T.concat ["grammar", lifTime, gArgs, ";"]
        , cats
        , bind
        ]

instance Linearize [Dependency] where
  lin ds = do
    let (ns, bs) = span isNormal $ List.sort ds
    return
      . T.unlines
      $ mapMaybe (uncurry mapList) [("[dependencies]", ns), ("[build-dependencies]", bs)]
   where
    mapList :: Text -> [Dependency] -> Maybe Text
    mapList _ [] = Nothing
    mapList header deps = Just . T.append (T.nr header) . T.unlines $ mapDep <$> deps
    mapDep (Dependency _ n v _) = T.concat [n, " = ", T.quote v]

instance Linearize (Set Dependency) where
  lin = lin . Set.toList

linDefWithGenerics :: RustConstraint b => FunctionDef -> BackendExec b Text
linDefWithGenerics f = (lin . (,f) =<<) . collectArgGenerics $ fnArgs f

linDefsWithGenerics :: RustConstraint b => [FunctionDef] -> BackendExec b Text
linDefsWithGenerics = fmap T.unparagraphs . mapM linDefWithGenerics

instance Linearize RustAbs where
  lin abs =
    T.unparagraphs
      <$> traverse ($ abs) [linP . absStructs, linP . absEnums, linDefsWithGenerics . absFunctions]
