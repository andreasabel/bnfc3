{-# LANGUAGE OverloadedStrings #-}

module BNFC.Backend.Haskell.Template where

import BNFC.CF

import BNFC.Backend.CommonInterface.Backend

import BNFC.Backend.Common.Utils as Utils

import BNFC.Backend.Haskell.Options
import BNFC.Backend.Haskell.State

import BNFC.Backend.Haskell.Utilities.Utils

import BNFC.Options.GlobalOptions

import BNFC.Prelude

import Control.Monad.State

import qualified Data.Map     as Map
import           Data.List   (intersperse)
import           Data.String (fromString)

import Prettyprinter

import System.FilePath (takeBaseName)

haskellTemplate :: LBNF -> State HaskellBackendState Result
haskellTemplate lbnf = do
  st <- get
  let
    cfName         = takeBaseName $ optInput $ globalOpt st
    rules          = filterRules $ astRules st
    tokensNames    = fst <$> tokens st
    inDirectory    = inDir $ haskellOpts st
    funct          = functor $ haskellOpts st
    template       = cf2template rules tokensNames cfName inDirectory funct
  return [(mkFilePath inDirectory cfName "Skel" "hs", template)]

  where

      filterRules :: [(Type, [(Label, ([Type], Map Integer ARHS))])]
                  -> [(Type, [(Label, ([Type], Map Integer ARHS))])]
      filterRules rules =
        filter
        (\(_,l) -> not (null l))
        ((\(f,s) -> (f, filterLabelsAST fNames s)) <$> rules)

      -- Functions names.
      fNames :: [String]
      fNames = toList <$> Map.keys (_lbnfFunctions lbnf)

cf2template :: [(Type, [(Label, ([Type], Map Integer ARHS))])]
            -> [CatName]
            -> String
            -> Bool
            -> Bool
            -> String
cf2template astRules tokens cfName inDir functor =
  docToString defaultLayoutOptions $ cf2doc astRules tokens cfName inDir functor

cf2doc :: [(Type, [(Label, ([Type], Map Integer ARHS))])]
       -> [CatName]
       -> String
       -> Bool
       -> Bool
       -> Doc ()
cf2doc astRules tokens cfName inDir functor = (vsep . intersperse emptyDoc) $
  prologue modName absName hasData : toBePrinted

  where

    datas =
      if null astRules
      then Nothing
      else Just $ printDatas absName functor astRules

    toks =
      if null tokens
      then Nothing
      else Just $ printTokens absName tokens

    toBePrinted = catMaybes [ toks, datas]

    hasData = not $ null astRules

    modName :: ModuleName
    modName = mkModule inDir cfName "Skel"
    absName :: ModuleName
    absName = mkModule inDir cfName "Abs"

prologue :: ModuleName -> ModuleName -> Bool -> Doc ()
prologue modName absName hasData = vsep $
  [ "-- Templates for pattern matching on abstract syntax"
  , emptyDoc
  , "{-# OPTIONS_GHC -fno-warn-unused-matches #-}"
  , emptyDoc
  , "module" <+> fromString modName <+> "where"
  , emptyDoc
  , "import Prelude (($), Either(..), String, (++), Show, show)"
  , emptyDoc
  ]
  ++
  Utils.when hasData
    [ "import qualified" <+> fromString absName
    , emptyDoc
    ]
  ++
  [ "type Err = Either String"
  , "type Result = Err String"
  , emptyDoc
  , "failure :: Show a => a -> Result"
  , "failure x = Left $ \"Undefined case: \" ++ show x"
  ]

printToken :: ModuleName -> CatName -> Doc ()
printToken absName catName = vsep
  [ "trans" <> tokenName <+> "::" <+> fromString absName <> dot <> tokenName <+>
    "-> Result"
  , "trans" <> tokenName <+> "x = case x of"
  , indent 2 $ fromString absName <> dot <> tokenName <+> "string" <+> "-> failure x"
  ]
  where
    tokenName :: Doc ()
    tokenName = (fromString . toList) catName

printTokens :: ModuleName -> [CatName] -> Doc ()
printTokens absName =
  vsep .
  intersperse emptyDoc .
  fmap (printToken absName)

printDatas :: ModuleName
           -> Bool
           -> [(Type, [(Label, ([Type], Map Integer ARHS))])]
           -> Doc ()
printDatas absName functor =
  vsep .
  intersperse emptyDoc .
  fmap (uncurry (printData absName functor))

printData :: ModuleName
          -> Bool
          -> Type
          -> [(Label, ([Type], Map Integer ARHS))]
          -> Doc ()
printData absName functor t labelsRhs = vsep
  [ "trans" <> tName <+> "::" <+>
    if functor
    then "Show a =>" <+> fromString absName <> dot <> tName <> "'" <+> "-> Result"
    else fromString absName <> dot <> tName <+> "-> Result"
  , "trans" <> tName <+> "x = case x of"
  , indent 2 $ vsep (printCase absName functor <$> labelsArhss)
  ]
  where
    tName :: Doc ()
    tName = fromString $ printTypeName t

    labelsArhss :: [(Label, ARHS)]
    labelsArhss = concatMap (\(l,(_,m)) -> (l,) <$> (snd <$> Map.toList m)) labelsRhs

printCase :: ModuleName -> Bool -> (Label, ARHS) -> Doc ()
printCase absName functor (l, arhs) =
  if functor
  then hsep
    [ fromString absName <> dot <> fromString (printLabelName l) <+> "_" <+>
      if null args then "-> failure x" else hsep args <+> "-> failure x"
    ]
  else hsep
    [ fromString absName <> dot <> fromString (printLabelName l) <+>
      if null args then "-> failure x" else hsep args <+> "-> failure x"
    ]
  where
    args :: [Doc ()]
    args = printArgs arhs
