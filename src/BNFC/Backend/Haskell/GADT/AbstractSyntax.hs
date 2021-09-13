{-# LANGUAGE OverloadedStrings #-}

module BNFC.Backend.Haskell.GADT.AbstractSyntax where

import BNFC.CF

import BNFC.Backend.CommonInterface.Backend

import BNFC.Backend.Haskell.AbstractSyntax (printFunctions)
import BNFC.Backend.Haskell.Options
import BNFC.Backend.Haskell.State

import BNFC.Backend.Haskell.Utilities.Utils as Utils

import BNFC.Options.GlobalOptions

import BNFC.Prelude

import Control.Monad.State

import qualified Data.Map     as Map
import           Data.List   (intersperse)
import           Data.String (fromString)

import Prettyprinter
import Prettyprinter.Render.String

import System.FilePath (takeBaseName, takeDirectory)

haskellAbstractSyntaxGADT :: LBNF -> State HaskellBackendState Result
haskellAbstractSyntaxGADT lbnf = do
  st <- get
  let pathToGrammar = optInput $ globalOpt st
      rules         = filterRules $ astRules st
      funs          = functions st
      toks          = tokens st
      tt            = tokenText $ haskellOpts st
  return []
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

cf2abs :: LBNF
       -> String
       -> [(Type, [(Label, ([Type], Map Integer ARHS))])]
       -> [(LabelName,Function)]
       -> [(CatName,TokenDef)]
       -> TokenText
       -> String
cf2abs lbnf cfName astRules functions toks tokenText =
  docToString defaultLayoutOptions $
    cf2doc lbnf cfName astRules functions toks tokenText

docToString :: LayoutOptions -> Doc () -> String
docToString layoutOpts = renderString . layoutSmart layoutOpts

cf2doc :: LBNF
       -> String
       -> [(Type, [(Label, ([Type], Map Integer ARHS))])]
       -> [(LabelName,Function)]
       -> [(CatName,TokenDef)]
       -> TokenText
       -> Doc ()
cf2doc lbnf cfFileName astRules functions toks tokenText = undefined
  (vsep . intersperse emptyDoc) $
    prologue hasPosTokens names usedBuiltins cfFileName tokenText emptyTree
    :
    catMaybes [dataAndInstances, funs]
  where
    dataNames    = printTypeName . fst <$> astRules
    tokenNames   = toList . fst <$> toks
    funNames     = toList . fst <$> functions
    names        = dataNames ++ tokenNames ++ funNames

    hasData      = not $ null astRules
    hasFunctions = not $ null $ _lbnfFunctions lbnf
    hasTokens    = not $ null toks
    hasPosTokens = any isPositionToken (_lbnfTokenDefs lbnf)

    emptyTree    = hasData || hasTokens || hasFunctions

    usedBuiltins = map (toList . printBuiltinCat) (Map.keys $ _lbnfParserBuiltins lbnf)

    dataAndInstances =
      if hasData || hasTokens
      then Just $ printData names
      else Nothing

    funs =
      if Map.null (_lbnfFunctions lbnf)
      then Nothing
      else Just $ printFunctions False functions

prologue :: Bool
         -> [String]
         -> [String]
         -> String
         -> TokenText
         -> Bool
         -> Doc ()
prologue hasPosTokens toExport usedBuiltins cfFileName tokenText emptyTree = vsep
  [ "-- For GHC version 7.10 or higher"
  , emptyDoc
  , pragmas emptyTree
  , emptyDoc
  , "module" <+> "Abs" <> fromString cfFileName <+> exports <+> "where"
  , emptyDoc
  , imports usedBuiltins hasPosTokens tokenText
  ]
  where
    exports :: Doc ()
    exports = parens $ hsep $ intersperse comma $
      [if emptyTree then "Tree" else "Tree(..)"] ++ (fromString <$> toExport) ++
      ["johnMajorEq", "module ComposOp"]

pragmas :: Bool -> Doc ()
pragmas emptyTree = vsep $
  [ "{-# LANGUAGE GADTs, KindSignatures, DataKinds #-}" ]
  ++
  Utils.when emptyTree [ "{-# LANGUAGE EmptyCase #-}" ]
  ++
  ["{-# LANGUAGE LambdaCase #-}"]
  ++
  [ emptyDoc
  , "{-# OPTIONS_GHC -fno-warn-unused-binds #-}"
    -- unused-local-binds would be sufficient, but parses only from GHC 8.0
  , "{-# OPTIONS_GHC -fno-warn-unused-imports #-}"
  , "{-# OPTIONS_GHC -fno-warn-unused-matches #-}"
  , "{-# OPTIONS_GHC -fno-warn-incomplete-patterns #-}"
    -- defects of coverage checker, e.g. in 8.2.2, may lead to warning
    -- about exceeded iterations for pattern match checker
  , "{-# OPTIONS_GHC -fno-warn-overlapping-patterns #-}"
  ]

imports :: [String] -> Bool -> TokenText -> Doc ()
imports usedBuiltins hasPosTokens tokenText = vsep
  [ "import Prelude ((.), (>), (&&), (==))"
  , if hasPosTokens
    then "import qualified Prelude as T" <+> tupled (fromString <$> ("Int" : usedBuiltins))
    else "import qualified Prelude as T" <+> tupled (fromString <$> usedBuiltins)
  , "import qualified Prelude as P"
  , emptyDoc
  , "import ComposOp"
  , emptyDoc
  , tokenTextImport tokenText
  ]

-- Dummy types.
printData :: [String]
          -> Doc ()
printData names = vsep
  [ "data Tag =" <+> (hsep . intersperse pipe) (fromString . (++ "_") <$> names)
  , vsep $ mkType <$> names
  ]
  where
    mkType :: String -> Doc ()
    mkType name = "type" <+> fromString name <+> "=" <+> "Tree" <+>
      fromString ("'" ++ name ++ "_")

-- Print Tree data type.
printTree :: [String]
          -> [(Type, [(Label, ([Type], Map Integer ARHS))])]
          -> [(CatName,TokenDef)]
          -> Doc ()
printTree usedBuiltins astRules toks = vsep
  [ "data Tree (a :: Tag) where"
  , indent 4 $ vsep
    [ vsep $ catFields  <$> astRules
    , vsep $ tokenField <$> toks
    ]
  ]
  where
    catFields :: (Type, [(Label, ([Type], Map Integer ARHS))]) -> Doc ()
    catFields (t, ls) = vsep $ printCase <$> ls
      where
        printCase :: (Label, ([Type], Map Integer ARHS)) -> Doc ()
        printCase (l, (ts, _)) = fromString (printLabelName l) <+> "::" <+>
          (hsep . intersperse "->") (printType <$> ts) <+>
          "-> Tree" <+> fromString ("'" ++ printTypeName t ++ "_")

        printType :: Type -> Doc ()
        printType ty =
          applyWhen (isListType ty) brackets $
          applyWhen (isTypeBuiltin ty) addQualified $
          fromString $ printTypeName ty

        applyWhen :: Bool -> (a -> a) -> a -> a
        applyWhen True  f x = f x
        applyWhen False _ x = x
        addQualified :: Doc () -> Doc ()
        addQualified name = "T." <> name
        isTypeBuiltin :: Type -> Bool
        isTypeBuiltin ty = printTypeName ty `elem` usedBuiltins

    tokenField :: (CatName,TokenDef) -> Doc ()
    tokenField (cName, TokenDef PositionToken _)   =
      (fromString . toList) cName <+> ":: ((Int,Int),String) ->" <+> "Tree" <+>
      (fromString . toList) ("'" ++ toList cName ++ "_")
    tokenField (cName, TokenDef NoPositionToken _) =
      (fromString . toList) cName <+> ":: String ->" <+> "Tree" <+>
      (fromString . toList) ("'" ++ toList cName ++ "_")

composInstances :: [(Label, [Type])] -> Doc ()
composInstances labelsRhs = vsep
  [ "instance Compos Tree where"
  , indent 2 "compos r a f = \\case"
  , indent 6 $ vsep $ treeCase <$> labelsRhs
  , indent 6 "t -> r t"
  ]
  where

    treeCase :: (Label, [Type]) -> Doc ()
    treeCase = undefined


showInstances :: Doc ()
showInstances = undefined

ordering :: Doc ()
ordering = undefined

indexes :: [(Label, [Type])]
        -> [String]
        -> Doc ()
indexes labelsRhs tokNames = vsep
  [ "index :: Tree c -> P.Int"
  , indexCases
  ]
  where
    indexCases :: Doc ()
    indexCases = vsep $
      (\(d,i) -> "index" <+> d <+> "=" <+> fromString (show i))
      <$>
      zip ((catArg <$> labelsRhs) ++ (tokArg <$> tokNames)) [(1::Integer)..]

    catArg :: (Label, [Type]) -> Doc ()
    catArg (l, ts) = parens ( fromString (printLabelName l) <+>
      hsep (replicate (length ts) "_") )

    tokArg :: String -> Doc ()
    tokArg cName = parens ( fromString cName <+> "_")
