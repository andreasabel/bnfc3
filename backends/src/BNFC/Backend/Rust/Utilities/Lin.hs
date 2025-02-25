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
import BNFC.Backend.Rust.Utilities.StdLib
import BNFC.Backend.Rust.Utilities.StdLib (toVecType)
import BNFC.Backend.Rust.Utilities.Text (rawStringIfNeeded)
import BNFC.Backend.Rust.Utilities.Text qualified as T
import BNFC.Backend.Rust.Utilities.Types

getNonEmpty :: Text -> Maybe Text
getNonEmpty x = if T.null x then Nothing else Just x

flattened :: RustConstraint b => BackendExec b Text -> BackendExec b Text -> BackendExec b Text
flattened = (asks (noFlatAst . envBackendOpts) >>=) `comp2` bool

class Linearize a where
  lin :: RustConstraint b => a -> BackendExec b Text

class LinearizeMaybe a where
  linMaybe :: RustConstraint b => a -> BackendExec b (Maybe Text)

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

instance LinearizeMaybe [Attribute] where
  linMaybe attrs = do
    as <- mapM lin attrs
    return $ if null as then Nothing else Just . T.unlines $ as

instance Linearize Type where
  lin = \case
    Exact t -> lin t
    Box t -> toBoxType <$> lin t
    AbsType t -> lin t
    Vec t -> toVecType <$> lin t
    Borrow t -> T.append "&" <$> lin t
    BorrowMut t -> T.append "&mut " <$> lin t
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
        fs -> T.encircle " {\n" "}" . T.concat . fmap (T.encircle "    " ",\n") $ fs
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
    attrs <- fmap T.fromMaybe . linMaybe . structAttrs $ s
    vis <- fmap (T.maybe T.spacer) . linMaybe . structVisibility $ s
    ident <- lin . structIdent $ s
    fields <- lin . structFields $ s
    -- impls <- linMaybe . (structIdent s,) . structImpls $ s
    impl <- lin . (structIdent s,) . structImpl $ s
    let semicolon = if isTupleStruct s then ";" else ""
    --     struct = T.concat [attrs, vis, "struct ", ident, fields, semicolon]
    -- linP . catMaybes $ [Just struct, impl]
    return $ T.concat [attrs, vis, "struct ", ident, fields, semicolon, "\n\n", impl]

instance Linearize EnumDef where
  lin e = do
    attrs <- fmap T.fromMaybe . linMaybe . enumAttrs $ e
    vis <- fmap (T.maybe T.spacer) . linMaybe . enumVisibility $ e
    ident <- lin . enumIdent $ e
    variants <- linConcat (T.concat . fmap (T.encircle "    " "\n")) . enumVariants $ e
    -- impls <- linMaybe . (enumIdent e,) . enumImpls $ e
    impl <- lin . (enumIdent e,) . enumImpl $ e
    -- let enum = T.concat [attrs, vis, "enum ", ident, " {\n", variants, "}"]
    -- linP . catMaybes $ [Just enum, impl]
    return $ T.concat [attrs, vis, "enum ", ident, " {\n", variants, "}", "\n\n", impl]

instance Linearize EnumVariant where
  lin v = do
    attrs <- fmap T.fromMaybe . linMaybe . variantAttrs $ v
    ident <- lin . variantIdent $ v
    fields <- lin . variantFields $ v
    return $ T.concat [attrs, ident, fields, ","]

instance Linearize FunctionDef where
  lin f = do
    ident <- lin . fnIdent $ f
    args <- linConcat T.uncsvs . fnArgs $ f
    ret <- lin . fnRet $ f
    vis <- fmap (T.maybe T.spacer) . linMaybe . fnVis $ f
    let firstLine = T.concat [vis, "fn ", ident, "(", args, ") -> ", ret, " {"]
        body = T.unlines . fmap T.indent $ fnBody f
    return . T.concat $ [firstLine, "\n", body, "}"]

instance Linearize FunctionArg where
  lin a = do
    ident <- lin . argIdent $ a
    t <- lin . argType $ a
    return $ T.concat [ident, ": ", t]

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
    fns <- linP . toList $ implFns
    let indentNonEmpty x = if T.null x then "" else "    " <> x
    let fns' = T.unlines . map indentNonEmpty . T.lines $ fns
    return $ T.concat ["impl ", ident, " {\n", fns', "}"]

instance Linearize (Ident, ImplForBlock) where
  lin (implIdent, ImplForBlock {implFor, implForFns}) = do
    for <- lin implFor
    ident <- lin implIdent
    fns <- linP . toList $ implForFns
    let indentNonEmpty x = if T.null x then "" else "    " <> x
    let fns' = T.unlines . map indentNonEmpty . T.lines $ fns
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
    opts <- asks envBackendOpts
    let indent = \text -> T.replicate 8 " " <> text

    symKws <- mapM lin (Map.toList symbolsAndKeywords)
    builtins <- mapM lin (Set.toList builtinTokens)
    tokens <- mapM lin (Map.toList customTokens)

    let content =
          T.concatParagraphs
            [ map indent ("// Symbols and keywords" : symKws)
            , map indent ("// Builtin tokens" : builtins)
            , map indent ("// Text tokens" : tokens)
            ]
    return
      . T.unlines
      $ [ "extern {"
        , "    type Location = ();"
        , "    type Error = lexer::Error;"
        , ""
        , "    enum lexer::Token {"
        , content
        , "    }"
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
      $ mapMaybe (uncurry list) [("[dependencies]", ns), ("[build-dependencies]", bs)]
   where
    list :: Text -> [Dependency] -> Maybe Text
    list _ [] = fail $ "No dependencies"
    list header deps = Just . T.append (header <> "\n") . T.unlines . fmap dep $ deps

    dep :: Dependency -> Text
    dep (Dependency _ n v _) = T.concat [n, " = ", T.quote v]
