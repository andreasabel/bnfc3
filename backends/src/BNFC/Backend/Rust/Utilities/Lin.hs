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

import BNFC.Interface
import BNFC.Prelude
import BNFC.Utils.Text qualified as T
import Data.Text qualified as T

import BNFC.Backend.Rust.Utilities.Abs
import BNFC.Backend.Rust.Utilities.Types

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
    Primitive t -> lin t
    Box t -> T.encircle "::std::boxed::Box<" ">" <$> lin t
    Compound t -> lin t
    Vec t -> T.encircle "::std::vec::Vec<" ">" <$> lin t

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
        fs -> T.encircle " {\n" "}" . T.concat . fmap (T.encircle "  " ",\n") $ fs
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
    let semicolon = if isTupleStruct s then ";" else ""
    return $ T.concat [attrs, vis, "struct ", ident, fields, semicolon]

instance Linearize EnumDef where
  lin e = do
    attrs <- fmap T.fromMaybe . linMaybe . enumAttrs $ e
    vis <- fmap (T.maybe T.spacer) . linMaybe . enumVisibility $ e
    ident <- lin . enumIdent $ e
    variants <- linConcat (T.concat . fmap (T.encircle "  " "\n")) . enumVariants $ e
    return $ T.concat [attrs, vis, "enum ", ident, " {\n", variants, "}"]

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
    let body = fnBody f
    return $ T.concat ["fn ", ident, "(", args, ") -> ", ret, " {\n  ", body, "\n}"]

instance Linearize FunctionArg where
  lin a = do
    ident <- lin . argIdent $ a
    t <- lin . argType $ a
    return $ T.concat [ident, ": ", t]
