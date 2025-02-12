{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

module Commands.List where

import BNFC.Backends
import BNFC.Interface.Backend
import BNFC.Interface.Manifest
import BNFC.Prelude
import Options.Applicative as A

{-
data Item = Foo | Bar | Baz

class Class a where
  str :: String

instance Class 'Foo where
  str = "foo"
instance Class 'Bar where
  str = "bar"
instance Class 'Baz where
  str = "baz"

mapItems :: (forall i. Class i => a) -> [a]
mapItems f = f @'Foo : f @'Bar : f @'Baz : []

useMap :: [String]
useMap = mapItems mapper
 where
  mapper :: forall i. Class i => String
  mapper = str @i

-- useMap should be ["foo", "bar", "baz"]
-}

allInfo :: [Info]
allInfo =
  getInfo @'Agda
    : getInfo @'C
    : getInfo @'Cpp
    : getInfo @'Haskell
    : getInfo @'Java
    : getInfo @'Latex
    : getInfo @'OCaml
    : getInfo @'Rust
    : getInfo @'Txt2Tags
    : []

runList :: ListOptions -> IO ()
runList opts = mapM_ (putStrLn . unpack . summary . iManifest) allInfo
 where
  summary :: Manifest -> Text
  summary mani =
    name
      <> " (`bnfc "
      <> commandName
      <> "`): "
      <> k
      <> " - "
      <> description
   where
    Manifest
      { name
      , commandName
      , description
      , kind
      } = mani

    k :: Text
    k = pack $ case kind of
      [] -> "no declared kind"
      (x : xs) -> foldl (\ss s -> (show s) ++ "/" ++ ss) (show x) xs

type ListOptions = ()

parseListOptions :: A.Parser ()
parseListOptions = pure ()

data Info = Info
  { iManifest :: Manifest
  , iFeatures :: Features ()
  }

getInfo :: forall b. Backend b => Info
getInfo =
  Info
    { iManifest = manifest @b
    , iFeatures = eraseFeatures (features @b)
    }

eraseFeatures :: forall b. Features b -> Features ()
eraseFeatures feat =
  Features
    { featDuplicateNames = eraseSupport (featDuplicateNames feat)
    , featLayoutSyntax = eraseSupport (featLayoutSyntax feat)
    , featPositionTokens = eraseSupport (featPositionTokens feat)
    , featMakefile = eraseSupport (featMakefile feat)
    }

eraseSupport :: forall b. FeatureSupport b -> FeatureSupport ()
eraseSupport Supported = Supported
eraseSupport Unsupported = Unsupported
eraseSupport (Dependent _ r) = Dependent (pure False) r
