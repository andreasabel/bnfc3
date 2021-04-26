{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

module BNFC.Backend.Haskell.Printer1 where

import BNFC.Backend.Haskell.PrinterUtils

import BNFC.Backend.CommonInterface.FunctionalPrinter

import BNFC.CF

import BNFC.Prelude

import BNFC.Types.Position

import           Data.Char
import qualified Data.Map    as Map
import           Data.List   (intersperse)
import qualified Data.Set    as Set
import           Data.String (fromString)

import Prettyprinter
import Prettyprinter.Render.String

printer2string :: LBNF -> String -> String
printer2string lbnf cfName = docToString defaultLayoutOptions $ cf2printer lbnf cfName

docToString :: LayoutOptions -> Doc () -> String
docToString layoutOpts = renderString . layoutSmart layoutOpts

cf2printer :: LBNF -> String -> Doc ()
cf2printer lbnf cfName = undefined

printPrologue :: LBNF -> String -> Doc ()
printPrologue lbnf cfName = (vsep . intersperse emptyDoc) $
  [ printPragmas, printModule cfName, printImports
  , annUtilities, printTree, streamTree, printDocTree
  , printRenderTree, prtPrec, printClass, prtOverlappable
  , prtInteger, prtDouble, prtChar ]
  where
    fNames = toList <$> Map.keys (_lbnfFunctions lbnf)
    processedCats = Map.keys $ processASTRules fNames (_lbnfASTRules lbnf)
    lstcts = _listCats lbnf
    annUtilities = printAnn
      (tokens lbnf)
      (cats (Set.toList (Set.difference (Set.fromList processedCats) (Set.fromList lstcts))))
      (listcats lstcts)

    printPragmas :: Doc ()
    printPragmas = vsep
      [ "{-# LANGUAGE CPP #-}"
      , "#if __GLASGOW_HASKELL__ <= 708"
      , "{-# LANGUAGE OverlappingInstances #-}"
      , "#endif"
      , "{-# LANGUAGE FlexibleInstances #-}"
      , "{-# LANGUAGE OverloadedStrings #-}"
      , "{-# OPTIONS_GHC -fno-warn-incomplete-patterns #-}" ]

    printModule :: String -> Doc ()
    printModule s =
      hang 2 $ vsep
        [ "module" <+> fstCharUpperDoc s <> ".Print" <+> "where"
          , "(" <+> "printTree"
          , "(" <+> "streamTree"
          , "," <+> "renderTree"
          , ")" ]

    printImports :: Doc ()
    printImports = vsep
      [ "import Data.Text (unpack)"
      , emptyDoc
      , "import Prettyprinter"
      , "import Prettyprinter.Render.Util.SimpleDocTree"
      , "import Prettyprinter.Render.Terminal" ]

    printTree :: Doc ()
    printTree = vsep
      [ "-- | The top-level printing method."
      , "printTree :: a -> String"
      , "printTree = renderTree . streamTree" ]

    streamTree :: Doc ()
    streamTree = vsep
      [ "streamTree :: a -> SimpleDocStream AnsiStyle"
      , "streamTree a = layoutSmart defaultLayoutOptions $ annToAnsiStyle (docTree 0 a)" ]

    printDocTree :: Doc ()
    printDocTree = vsep
      [ "docTree :: Int -> a -> Doc Ann"
      , "docTree = prt" ]

    printClass :: Doc ()
    printClass = hang 2 $ vsep
      [ "Class Print a where"
      , "prt :: Int -> a -> Doc Ann"
      , "prtList :: Int -> [a] -> Doc Ann"
      , "prtList i = hsep $ map (prt i)" ]

    prtOverlappable :: Doc ()
    prtOverlappable = hang 2 $ vsep
      [ "instance {-# OVERLAPPABLE #-} Print a => Print [a] where"
      , "prt = prtList" ]

    printRenderTree :: Doc ()
    printRenderTree = vsep
      [ "renderTree :: SimpleDocStream AnsiStyle -> String"
      , "renderTree = unpack . renderLazy" ]

    prtPrec :: Doc ()
    prtPrec = vsep
      [ "prPrec :: Int -> Int -> Doc AnsiStyle -> Doc AnsiStyle"
      , "prPrec i j doc = if j < i then doc else parens doc" ]

    prtInteger :: Doc ()
    prtInteger = vsep
      [ "instance Print Integer where"
      , indent 2 "prt _ x = fromString $ show x" ]

    prtDouble :: Doc ()
    prtDouble = vsep
      [ "instance Print Double where"
      , indent 2 "prt _ x = fromString $ show x" ]

    prtChar :: Doc ()
    prtChar = vsep
      [ "instance Print Char where"
      , indent 2 $ vsep
          [ "prt _ x = fromString [x]"
          , "prtList _ x = fromString x" ] ]

processASTRules :: [String] -> ASTRules
                   -> Map Cat (Map Label (Integer, WithPosition ARuleRHS))
processASTRules fNames astRules = astRules'''
  where
    astRules' :: ASTRules
    astRules'  = Map.filter (\a -> Map.size a /= 0)
      $ Map.map (filterLabels fNames) astRules
    astRules'' = Map.mapWithKey addPrec astRules'
    addPrec :: Cat -> Map Label (WithPosition ARuleRHS)
               -> Map Label (Integer, WithPosition ARuleRHS)
    addPrec category labelsRhs = Map.map (getCatPrec category,) labelsRhs
    astRules''' :: Map Cat (Map Label (Integer, WithPosition ARuleRHS))
    astRules''' =
      Map.mapKeysWith
      Map.union
      removePrecedence
      astRules''
    removePrecedence :: Cat -> Cat
    removePrecedence = \case
      (Cat a)         -> Cat a
      (ListCat c)     -> ListCat c
      (CoerceCat x _) -> Cat $ BaseCat x


builtinRules :: BuiltinsRules
builtinRules = undefined
