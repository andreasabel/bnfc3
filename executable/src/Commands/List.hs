{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

module Commands.List where

import BNFC.Backends
import BNFC.Interface
import BNFC.Prelude
import Data.String.Interpolate (i)
import Data.Text qualified as T
import Options.Applicative (Parser, help, long, short, switch)
import Prettyprinter.Render.Text (renderStrict)

import Commands.List.Table
import Commands.Utils

type ListResult = ()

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

runList :: ListOptions -> IO (ListResult, [Text])
runList opts = runCommandM $ do
  if loRules opts
    then forM_ allInfo $ \info -> do
      output . T.unwords . summary $ info
      mapM_ output . linearizeTable . rulesList $ info
      output ""
    else
      let tables = fromRows . map summary $ allInfo
       in mapM_ output
            . linearizeTable
            $ tables

  output ""
  mapM_ output fullFeatureTable
  pure ()

summary :: Info -> TableRow
summary info =
  [ [i|#{name} (`bnfc #{commandName}`): |]
  , k
  , " - "
  , description
  ]
 where
  Manifest {name, commandName, description, kind} = iManifest info
  k :: Text
  k = pack $ case kind of
    [] -> "no declared kind"
    (x : xs) -> foldl (\ss s -> (show s) ++ "/" ++ ss) (show x) xs

rulesList :: Info -> Table
rulesList info =
  fromRows
    . map f
    $ [ ("Category rule", iCatRule)
      , ("Label rule", iLabelRule)
      , ("Define rule", iDefineRule)
      , ("Argument rule", iArgRule)
      ]
 where
  f :: (Text, Info -> Rule) -> TableRow
  f (name, r) =
    [ [i| - #{name}: |]
    , renderStrict . layoutPretty defaultLayoutOptions . pretty . r $ info
    ]

fullFeatureTable :: [Text]
fullFeatureTable = tableContent ++ app
 where
  (table, appendix) = featuresTable
  tableContent = addRowSep "-" . linearizeTable . addColSep "|" $ table
  app = zipWith (\idx text -> [i|(#{idx}): #{text}|]) [(1 :: Int) ..] appendix

featuresTable :: (Table, [Text])
featuresTable = (fromRows (header : rows), reverse appendix)
 where
  header = "" : map (name . iManifest) allInfo
  (rows, appendix) = runState (mapM makeRow allItems) []

makeRow :: Feature -> State [Text] TableRow
makeRow feat =
  (mapM (featureMarker . getFeature feat . iFeatures) allInfo)
    >>= (pure . (featureName feat :))

featureName :: Feature -> Text
featureName DuplicateNames = "Colliding Cat/Label"
featureName LayoutSyntax = "Layout syntax"
featureName Makefile = "Makefile"
featureName PositionTokens = "Position tokens"
featureName RegexMinus = "Regex minus"

featureMarker :: FeatureSupport () -> State [Text] Text
featureMarker Supported = pure " + "
featureMarker Unsupported = pure " - "
featureMarker (Dependent _ d) =
  modify (d :) >> gets length <&> \x -> [i|(#{x})|]

data ListOptions
  = ListOptions
  { loRules :: Bool
  }

parseListOptions :: Parser ListOptions
parseListOptions = ListOptions <$> oRules
 where
  oRules = switch (short 'r' <> long "rules" <> help "Display all rules")

data Info = Info
  { iManifest :: Manifest
  , iFeatures :: Features ()
  , iCatRule :: Rule
  , iLabelRule :: Rule
  , iDefineRule :: Rule
  , iArgRule :: Rule
  }

getInfo :: forall b. Backend b => Info
getInfo =
  Info
    { iManifest = manifest @b
    , iFeatures = eraseFeatures (features @b)
    , iCatRule = categoryRule @b
    , iLabelRule = labelRule @b
    , iDefineRule = defineRule @b
    , iArgRule = argRule @b
    }

eraseFeatures :: forall b. Features b -> Features ()
eraseFeatures feat =
  Features
    { featDuplicateNames = eraseSupport (featDuplicateNames feat)
    , featLayoutSyntax = eraseSupport (featLayoutSyntax feat)
    , featPositionTokens = eraseSupport (featPositionTokens feat)
    , featMakefile = eraseSupport (featMakefile feat)
    , featRegexMinus = eraseSupport (featRegexMinus feat)
    }

eraseSupport :: forall b. FeatureSupport b -> FeatureSupport ()
eraseSupport Supported = Supported
eraseSupport Unsupported = Unsupported
eraseSupport (Dependent _ r) = Dependent (pure False) r
