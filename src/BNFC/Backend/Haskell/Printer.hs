{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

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

import BNFC.Backend.Haskell.PrinterUtils

import Prettyprinter
import Prettyprinter.Render.String

import Text.Show.Pretty (ppShow)

printer2string :: LBNF -> String -> String
printer2string lbnf cfName = docToString defaultLayoutOptions $ cf2printer lbnf cfName

docToString :: LayoutOptions -> Doc () -> String
docToString layoutOpts = renderString . layoutSmart layoutOpts

cf2printer :: LBNF -> String -> Doc ()
cf2printer lbnf cfName =
  (vsep . intersperse emptyDoc) $
    [ astRules, printPragmas, printModule cfName, printImports
    , annUtilities, printTree, streamTree, printDocTree
    , printRenderTree, prtPrec, printClass, prtOverlappable, prtInteger, prtDouble
    , prtChar ] ++ toBePrinted
  where
    fNames = toList <$> Map.keys (_lbnfFunctions lbnf)
    processedCats = Map.keys $ processASTRules fNames (_lbnfASTRules lbnf)
    astRules = fromString $ ppShow $ processASTRules fNames (_lbnfASTRules lbnf)
    annUtilities = printAnn (tokens lbnf) (cats processedCats)

    overlapInstances =
      if null $ _listCats lbnf
      then Nothing
      else Just $ printListCatOverlaps cfName (_listCats lbnf)

    tokenPrintInstances =
      if Map.null $ _lbnfTokenDefs lbnf
      then Nothing
      else Just $ printTokenInstances cfName $ _lbnfTokenDefs lbnf

    catPrintInstances =
      if Map.null $ _lbnfASTRules lbnf
      then Nothing
      else Just $ printCatInstances fNames cfName $ _lbnfASTRules lbnf

    toBePrinted = catMaybes [overlapInstances, tokenPrintInstances, catPrintInstances]

printTokenInstances :: String -> TokenDefs -> Doc ()
printTokenInstances cfName =
  vsep . intersperse emptyDoc . fmap (uncurry (printTokenInstance cfName)) . Map.toList

printTokenInstance :: String -> CatName -> WithPosition TokenDef -> Doc ()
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
    cat' = parseTokenName cName
    absModule = fstCharUpperDoc cfName <> "." <> "Abs" <> "."
    rhs = "=" <+> "token" <+> parens "fromString i"

printCatInstances :: [String] -> String -> ASTRules -> Doc ()
printCatInstances fNames cfName =
  vsep .
  intersperse emptyDoc .
  fmap (uncurry (printCatInstance cfName)) .
  Map.toList .
  processASTRules fNames

printCatInstance :: String
                    -> Cat
                    -> Map Label (Integer, WithPosition ARuleRHS)
                    -> Doc ()
printCatInstance cfName category labelsRhs =
  hang 2 $ vsep
    [ "instance Print" <+> absModule <> cat'
        <+> "where"
    , hang 2 $ vsep [ "prt i e = case e of", instances ]
    , prtListInstances ]
  where
    cat' = parseCat category
    absModule = fstCharUpperDoc cfName <> "." <> "Abs" <> "."
    instances = vsep $
      (absModule <>)
      <$>
      fmap (uncurry printConstructorInstance) (Map.toList labelsRhs)

prtListInstances :: Doc ()
prtListInstances = vsep
  [ "prtList _ [] = emptyDoc"
  , "prtList _ [x] = prt i 0 x"
  , "prtlist _ (x:xs) = hsep $ [prt 0 x, comma, prt 0 xs]"
  ]

printConstructorInstance :: Label -> (Integer, WithPosition ARuleRHS) -> Doc ()
printConstructorInstance label (prec, WithPosition _ rhs) =
  (fromString . printLabelName) label <+> printArgs rhs
    <+> "->" <+> "prPrec i" <+> (fromString . show) prec
    <+> "$ hsep" <+> brackets (hsep $ rhsToPrint rhs)

rhsToPrint :: ARuleRHS -> [Doc ()]
rhsToPrint rhs = punctuate comma $ prtItem <$> zip anns itemsWithPrec
  where
    prtItem :: (String,(String, Integer)) -> Doc ()
    prtItem (a,(s,p)) =
      if null a
      then prt
      else fromString a <+> prt
      where
        prt = parens ("prt" <+> (fromString . show) p <+> fromString s)
    itemsWithPrec = indexVars $ aruleRHS rhs
    anns = annotations $ aruleRHS rhs

printArgs :: ARuleRHS -> Doc ()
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

printListCatOverlaps :: String -> [Cat] -> Doc ()
printListCatOverlaps cfName categories =
  (vsep . intersperse emptyDoc) $ (printListCatOverlap cfName) <$> categories

printListCatOverlap :: String -> Cat -> Doc ()
printListCatOverlap cfName category = hang 2 $ vsep
  [ "instance Print" <+> brackets t <+> "where"
  , "prt = prtList"]
  where
    cat' = fromString $ printCatName category
    t = fstCharUpperDoc cfName <> "." <> "Abs" <> "." <> cat'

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
      , "," <+> "renderTree"
      , ")" ]

printImports :: Doc ()
printImports = vsep
  [ "import Data.Text as Text"
  , emptyDoc
  , "import Prettyprinter"
  , "import Prettyprinter.Render.Util.SimpleDocTree"
  , emptyDoc
  , "import qualified System.Console.ANSI as ANSI" ]

printTree :: Doc ()
printTree = vsep
  [ "-- | The top-level printing method."
  , "printTree :: a -> String"
  , "printTree = renderTree . streamTree" ]

streamTree :: Doc ()
streamTree = vsep
  [ "streamTree :: a -> SimpleDocStream Ann"
  , "streamTree a = layoutSmart defaultLayoutOptions (docTree 0 a)" ]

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
  [ renderTree
  , hang 4 $ vsep
            [ indent 2 "where"
              , "renderTree' :: SimpleDocTree Ann -> String"
            , renderTree' ] ]
  where
    renderTree :: Doc ()
    renderTree = vsep
      [ "renderTree :: SimpleDocStream Ann -> String"
      , "renderTree = renderTree' . treeForm" ]
    renderTree' :: Doc ()
    renderTree' = hang 2 $ vsep
      [ "renderTree' tree = case tree of"
      , "STEmpty -> mempty"
      , "STChar c -> [c]"
      , "STText _ t -> show t"
      , "STLine i -> concat $ take i $ repeat" <+> dquotes space
      , "STAnn ann content -> renderTree content"
      , "STConcat contents -> renderTree <$> contents" ]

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
