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

import BNFC.Backend.Rust.Options
import BNFC.Backend.Rust.Utilities.Abs
import BNFC.Backend.Rust.Utilities.Dependency
import BNFC.Backend.Rust.Utilities.LalrAbs
import BNFC.Backend.Rust.Utilities.Mod
import BNFC.Backend.Rust.Utilities.StdLib
import BNFC.Backend.Rust.Utilities.Text (rawStringIfNeeded)
import BNFC.Backend.Rust.Utilities.Text qualified as T
import BNFC.Backend.Rust.Utilities.Types

getNonEmpty :: Text -> Maybe Text
getNonEmpty x = if T.null x then Nothing else Just x

flattened :: RustConstraint b => BackendExec b Text -> BackendExec b Text -> BackendExec b Text
flattened = (asks (noFlatAst . envBackendOpts) >>=) `comp2` bool
{-# INLINE flattened #-}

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
    AbsType t -> lin t
    Vec t -> toVecType <$> lin t
    Borrow t l -> do
      t' <- lin t
      l' <- linMaybe l
      return $ linBorrow t' l'
    BorrowMut t l -> do
      t' <- lin t
      l' <- linMaybe l
      return $ linBorrowMut t' l'
    Self -> return "Self"

linTypeQualified :: RustConstraint b => Type -> BackendExec b Text
linTypeQualified = \case
  Exact t -> lin t
  AbsType t -> T.append (modName ModAbs <> "::") <$> lin t
  Box t -> toBoxType <$> linTypeQualified t
  Vec t -> toVecType <$> linTypeQualified t
  Borrow t l -> do
    t' <- linTypeQualified t
    l' <- linMaybe l
    return $ linBorrow t' l'
  BorrowMut t l -> do
    t' <- linTypeQualified t
    l' <- linMaybe l
    return $ linBorrowMut t' l'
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
        fs -> T.encircle "(" ")" . T.uncsvs $ fs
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
    generics <- lin $ structGenerics s
    fields <- lin $ structFields s
    impl <- lin . (structIdent s,) $ structImpl s
    tImpls <- mapM lin $ structImplFors s
    let semicolon = if isTupleStruct s then ";" else ""
        struct = T.concat [attrs, vis, "struct ", ident, generics, fields, semicolon]
    linP $ [struct, impl] <> tImpls

instance Linearize EnumDef where
  lin e = do
    attrs <- linMaybeWith T.fromMaybe $ enumAttrs e
    vis <- linMaybeMap T.spacer $ enumVisibility e
    ident <- lin $ enumIdent e
    generics <- lin $ enumGenerics e
    variants <- linConcat (T.concat . fmap (T.encircle (T.indent "") "\n")) $ enumVariants e
    impl <- lin . (enumIdent e,) $ enumImpl e
    tImpls <- mapM lin $ enumImplFors e
    let enum = T.concat [attrs, vis, "enum ", ident, generics, " {\n", variants, "}"]

    linP $ [enum, impl] <> tImpls

instance Linearize EnumVariant where
  lin v = do
    attrs <- linMaybeWith T.fromMaybe $ variantAttrs v
    ident <- lin $ variantIdent v
    fields <- lin $ variantFields v
    return $ T.concat [attrs, ident, fields, ","]

instance Linearize LifeTimeParam where
  lin (LifeTimeParam ident bs) = do
    bounds <- T.nonNullMap (T.append ": ") . T.intercalate " + " <$> mapM lin bs
    return $ T.concat [ident, bounds]

instance Linearize TypeParam where
  lin (TypeParam i bs) = do
    ident <- lin i
    bounds <- T.nonNullMap (T.append ": ") . T.intercalate " + " <$> mapM lin bs
    return $ T.concat [ident, bounds]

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

instance Linearize FunctionDef where
  lin f = do
    ident <- lin $ fnIdent f
    generics <- lin $ fnGenerics f
    args <- linConcat T.uncsvs $ fnArgs f
    ret <- lin $ fnRet f
    vis <- linMaybeMap T.spacer $ fnVis f
    let firstLine = T.concat [vis, "fn ", ident, generics, "(", args, ") -> ", ret, " {"]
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

instance Linearize (Ident, ImplBlock) where
  lin (implIdent, ImplBlock {implFns}) = do
    ident <- lin implIdent
    fns <- linP $ toList implFns
    let indentNonEmpty x = if T.null x then "" else T.indent x
    let fns' = T.unlines . fmap indentNonEmpty $ T.lines fns
    return $ T.concat ["impl ", ident, " {\n", fns', "}"]

instance Linearize (Ident, ImplForBlock) where
  lin (implIdent, ImplForBlock {implFor, implForFns}) = do
    for <- linTypeQualified implFor
    ident <- lin implIdent
    fns <- linP $ toList implForFns
    let indentNonEmpty x = if T.null x then "" else T.indent x
    let fns' = T.unlines . fmap indentNonEmpty $ T.lines fns
    return $ T.concat ["impl ", ident, " for ", for, " {\n", fns', "}"]

instance Linearize [StructDef] where
  lin = fmap T.unparagraphs . mapM lin

instance Linearize [EnumDef] where
  lin = fmap T.unparagraphs . mapM lin

instance Linearize [FunctionDef] where
  lin = fmap T.unparagraphs . mapM lin

instance LinearizeMaybe [FunctionDef] where
  linMaybe [] = return Nothing
  linMaybe fs = Just <$> lin fs

instance Linearize (List1 FunctionDef) where
  lin = fmap T.unparagraphs . mapM lin . toList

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
    t <- lin catType
    cl <- mapM lin clauses
    let pre = T.concat [pub, n, ": ", t, " = "] -- pub Exp: abs::Exp =
    return $ case cl of
      [one] -> T.concat [pre, one, ";"]
      cs ->
        let body = map (T.encircle "    " ",") cs
         in T.unlines $ (pre <> "{") : body <> ["}"]

instance Linearize Clause where
  lin (CoerceClause items) = do
    let allArgs = all (not . isNonCapture) items
    T.intercalate " " <$> mapM lin (map (allArgs,) items)
  lin Clause {clauseLhs, callRhs, rhsExtras} = do
    let noArgs = all isNonCapture clauseLhs
    let allArgs = all (not . isNonCapture) clauseLhs
    let args = if noArgs then "" else ("<>" :: Text)
    lhs <- T.intercalate " " <$> mapM lin (map (allArgs,) clauseLhs)
    preArgs <- T.concat . fmap (\x -> x <> ", ") <$> mapM lin rhsExtras
    return [i|#{lhs} => #{callRhs}(#{preArgs}#{args})|]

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
    let imports = T.unlines lalrImports
    vars <- forM lalrVars $ \(ident, ty) -> do
      i <- lin ident
      t <- lin ty
      return $ T.concat [i, ": ", t]
    let gArgs = T.encircle "(" ")" <$?> T.intercalate ", " vars
    cats <- linP lalrCategories
    bind <- lin lalrParserBinding

    return
      . T.unparagraphs
      $ [ imports
        , T.concat ["grammar", gArgs, ";"]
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
