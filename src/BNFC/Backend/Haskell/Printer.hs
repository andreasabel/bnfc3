{-# LANGUAGE OverloadedStrings #-}

module BNFC.Backend.Haskell.Printer
  ( printer2string )

  where

import BNFC.CF
import BNFC.Prelude

import BNFC.Types.Position

import           Data.Char
import qualified Data.Map    as Map
import           Data.List   (intersperse)
import qualified Data.Set    as Set
import           Data.String (fromString)

import BNFC.Backend.Haskell.Utils

import Prettyprinter
import Prettyprinter.Render.String

printer2string :: LBNF -> String -> String
printer2string lbnf cfName = docToString defaultLayoutOptions $ cf2printer lbnf cfName

docToString :: LayoutOptions -> Doc ann -> String
docToString layoutOpts = renderString . layoutSmart layoutOpts

cf2printer :: LBNF -> String -> Doc ann
cf2printer lbnf cfName =
  (vsep . intersperse emptyDoc) $
    [ printPragmas, printModule cfName, importPrettyPrinter
    , printTree, printStreamTree, prtPrec, printRenderTree, concatDocs
    , printClass, prtInteger, prtDouble ] ++ toBePrinted
  where
    functions    = _lbnfFunctions lbnf
    fNames       = toList <$> Map.keys functions
    --usedBuiltins = (toList . printBuiltinCat) <$> (Map.keys $ _lbnfParserBuiltins lbnf)

    tokenPrintInstances =
      if Map.null $ _lbnfTokenDefs lbnf
      then Nothing
      else Just $ printTokenInstances cfName $ _lbnfTokenDefs lbnf

    catPrintInstances =
      if Map.null $ _lbnfASTRules lbnf
      then Nothing
      else Just $ printCatInstances fNames cfName $ _lbnfASTRules lbnf

    toBePrinted = catMaybes [tokenPrintInstances, catPrintInstances]

printTokenInstances :: String -> TokenDefs -> Doc ann
printTokenInstances cfName =
  vsep . intersperse emptyDoc . fmap (uncurry (printTokenInstance cfName)) . Map.toList

printTokenInstance :: String -> CatName -> (WithPosition TokenDef) -> Doc ann
printTokenInstance cfName cName (WithPosition _ tokenDef) =
  case tokenDef of
    (TokenDef PositionToken _)   ->
      hang 2 $ vsep
        [ "instance Print" <+> absModule <> cat'
            <+> "where"
        , "prt _ " <+> parens (absModule <> cat' <+> "(_,i)")
          <+> rhs ]
    (TokenDef NoPositionToken _) ->
      hang 2 $ vsep
        [ "instance Print" <+> absModule <> cat'
            <+> "where"
        , "prt _ " <+> parens (absModule <> cat' <+> "i")
          <+> rhs ]
  where
    cat' = parseCName cName
    absModule = fstCharUpperDoc cfName <> "." <> "Abs" <> "."
    rhs = "= fromString i"

printCatInstances :: [String] -> String -> ASTRules -> Doc ann
printCatInstances fNames cfName =
  vsep .
  intersperse emptyDoc .
  fmap (uncurry (printCatInstance cfName)) .
  Map.toList .
  (processASTRules fNames)

printCatInstance :: String
                    -> Cat
                    -> Map Label (Integer, WithPosition ARuleRHS)
                    -> Doc ann
printCatInstance cfName category labelsRhs =
  hang 2 $ vsep
    [ "instance Print" <+> absModule <> cat'
        <+> "where"
    , hang 2 $ vsep [ "prt i e = case e of", instances ] ]
  where
    cat' = parseCat category
    absModule = fstCharUpperDoc cfName <> "." <> "Abs" <> "."
    instances = vsep $ zipWith
      (<>)
      (repeat absModule)
      (fmap (uncurry printConstructorInstance) (Map.toList labelsRhs))

printConstructorInstance :: Label -> (Integer, WithPosition ARuleRHS) -> Doc ann
printConstructorInstance label (prec, WithPosition _ rhs) =
  (fromString . printLabelName) label <+> printArgs rhs
    <+> "->" <+> "prPrec i" <+> (fromString . show) prec
    <+> "$ hsep" <+> brackets (hsep $ rhsToPrint rhs)

rhsToPrint :: ARuleRHS -> [Doc ann]
rhsToPrint arhs = punctuate comma $ prtItem <$> itemsWithPrec
  where
    prtItem :: (String, Integer) -> Doc ann
    prtItem (s,p) = "prt" <+> (fromString . show) p <+> fromString s
    itemsWithPrec = indexVars $ aruleRHS arhs

printArgs :: ARuleRHS -> Doc ann
printArgs rhs = hsep $ (\(s,_) -> fromString s) <$> indexVars nTerminals
  where
    nTerminals = filter isNTerminal $ aruleRHS rhs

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
    addPrec category labelsRhs = Map.map (\r -> (getCatPrec category, r)) labelsRhs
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

printPragmas :: Doc ann
printPragmas = vsep $
  [ "{-# LANGUAGE CPP #-}"
  , "#if __GLASGOW_HASKELL__ <= 708"
  , "{-# LANGUAGE OverlappingInstances #-}"
  , "#endif"
  , "{-# LANGUAGE FlexibleInstances #-}"
  , "{-# LANGUAGE OverloadedStrings #-}"
  , "{-# OPTIONS_GHC -fno-warn-incomplete-patterns #-}" ]

printModule :: String -> Doc ann
printModule s =
  hang 2 $ vsep
    [ "module" <+> fstCharUpperDoc s <> ".Print" <+> "where"
      , "(" <+> "printTree"
      , "," <+> "renderTree"
      , ")" ]

importPrettyPrinter :: Doc ann
importPrettyPrinter = "import Prettyprinter"

printTree :: Doc ann
printTree = vsep
  [ "-- | The top-level printing method."
  , "printTree :: a -> String"
  , "printTree = renderString . streamTree" ]-- "printTree = renderTree . streamTree"

printStreamTree :: Doc ann
printStreamTree = vsep
  [ "streamTree :: a -> SimpleDocStream ann"
  , "streamTree a = layoutSmart defaultLayoutOptions (printDocTree a)" ]

printClass :: Doc ann
printClass = hang 2 $ vsep $
  [ "Class Print a where"
  , "prt :: Int -> a -> Doc ann"
  , "prtList :: Int -> [a] -> Doc ann"
  , "prtList i = vsep $ map (prt i)" ]

printRenderTree :: Doc ann
printRenderTree = vsep $ [ header, lhs ]
  where
    header = "renderTree :: SimpleDocStream ann -> String"
    lhs = "renderTree = renderString"

concatDocs :: Doc ann
concatDocs = vsep $
  [ "concatDocs :: [Doc ann] -> Doc ann"
  , "concatDocs = hsep" ]

prtPrec :: Doc ann
prtPrec = vsep $
  [ "prPrec :: Int -> Int -> Doc ann -> Doc ann"
  , "prPrec i j doc = if j < i then doc else parens doc" ]

prtInteger :: Doc ann
prtInteger = vsep $
  [ "instance Print Integer where"
  , indent 2 "prt _ x = fromString $ show x" ]

prtDouble :: Doc ann
prtDouble = vsep $
  [ "instance Print Double where"
  , indent 2 "prt _ x = fromString $ show x" ]
