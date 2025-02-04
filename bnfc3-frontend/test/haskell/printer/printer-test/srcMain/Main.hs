{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE StandaloneDeriving #-}

module Main where

import Alfa.Abs
import Alfa.Layout
import Alfa.Par
import Alfa.Print

import C.Abs
import C.Par
import C.Print

import C4.Abs
import C4.Par
import C4.Print

import Calc.Abs
import Calc.Par
import Calc.Print

import Core.Abs
import Core.Par
import Core.Print

import Cpp.Abs
import Cpp.Par
import Cpp.Print

import Cubicaltt.Abs
import Cubicaltt.Layout
import Cubicaltt.Par
import Cubicaltt.Print

import GF.Abs
import GF.Par
import GF.Print

import JavaletteLight.Abs
import JavaletteLight.Par
import JavaletteLight.Print

import LBNF.Abs
import LBNF.Par
import LBNF.Print

import OCL.Abs
import OCL.Par
import OCL.Print

import Prolog.Abs
import Prolog.Par
import Prolog.Print

import Test (final)

import Data.Text.Lazy (unpack)
import Prettyprinter.Render.Text (renderLazy)
import System.Exit (exitFailure)
import System.FilePath ((</>))

main :: IO ()
main = do
  putStrLn "\nTesting printer for grammars that don't use layouts.\n"
  mapM_ runTest exampleGrammars
  putStrLn "\nTesting printer for grammars that use layouts.\n"
  mapM_ runTestLayout exampleGrammarsLayout

runTest :: Example FilePath -> IO ()
runTest (Example grammar examples parser printer) = do
  files <- mapM readFile examples
  let parsed1 = mapM parser files
  case parsed1 of
    Left msg -> do
      putStrLn $ "First parsing failed for " ++ grammar ++ "\n" ++ msg
      exitFailure
    Right abs1 -> do
      let printed = map printer abs1
          parsed2 = mapM parser printed
      case parsed2 of
        Left msg ->
          do
            putStrLn $ "Second parsing failed for " ++ grammar ++ "\n" ++ msg
            exitFailure
        Right abs2 -> Test.final (abs1 == abs2) grammar

runTestLayout :: ExampleLayout FilePath -> IO ()
runTestLayout (ExampleLayout grammar examples parserLayout parser printer) = do
  files <- mapM readFile examples
  let parsed1 = mapM parserLayout files
  case parsed1 of
    Left msg -> do
      putStrLn $ "First parsing failed for " ++ grammar ++ "\n" ++ msg
      exitFailure
    Right abs1 -> do
      let printed = map printer abs1
          parsed2 = mapM parser printed
      case parsed2 of
        Left msg ->
          do
            putStrLn $ "Second parsing failed for " ++ grammar ++ "\n" ++ msg
            exitFailure
        Right abs2 -> putStrLn $ "Test was SUCCESSFUL for " ++ grammar

data Example a = forall b. Eq b => Example
  { grammarFile :: a
  -- ^ Name of the LBNF grammar file.
  , exampleInputs :: [a]
  -- ^ Files to test the generated parser with.
  , parsingFun :: String -> Either String b
  -- ^ Parsing function.
  , printingFun :: b -> String
  -- ^ Printing function.
  }

deriving instance Functor Example

data ExampleLayout a = forall b. Eq b => ExampleLayout
  { grammar :: a
  -- ^ Name of the LBNF grammar file.
  , examples :: [a]
  -- ^ Files to test the generated parser with.
  , parseFunLayout :: String -> Either String b
  -- ^ Parsing function.
  , parseFun :: String -> Either String b
  -- ^ Parsing function with layout resoluytion.
  , printFun :: b -> String
  -- ^ Printing function.
  }

deriving instance Functor ExampleLayout

-- Examples grammar that don't use layouts.
exampleGrammars :: [Example FilePath]
exampleGrammars =
  map
    (fmap prefix)
    [ ("C" </>) <$> Example "C.cf" ["Runtime.c", "Koe2.c", "Core.c"] cParser cPrinter
    , ("C" </>) <$> Example "C4.cf" ["Koe2.c"] c4Parser c4Printer
    , ("Calc" </>) <$> Example "Calc.cf" ["Example.calc"] calcParser calcPrinter
    , ("Cpp" </>) <$> Example "Cpp.cf" ["Example.cpp"] cppParser cppPrinter
    , ("GF" </>) <$> Example "GF.cf" ["Example.gf"] gfParser gfPrinter
    , ("Haskell-core" </>) <$> Example "Core.cf" ["AbsCore.hcr"] hsCoreParser hsCorePrinter
    , ("OCL" </>) <$> Example "OCL.cf" ["Example.ocl"] oclParser oclPrinter
    , ("Prolog" </>) <$> Example "Prolog.cf" ["Small.pl", "Simpsons.pl"] prologParser prologPrinter
    , ("Javalette" </>) <$> Example "JavaletteLight.cf" ["Koe.jll"] javaletteParser javalettePrinter
    , ("LBNF" </>) <$> Example "LBNF.cf" ["LBNF.cf"] lbnfParser lbnfPrinter
    ]
 where
  prefix file = "../../../../examples" </> file

-- Examples grammar that use layouts.
exampleGrammarsLayout :: [ExampleLayout FilePath]
exampleGrammarsLayout =
  map
    (fmap prefix)
    [ ("Alfa" </>)
        <$> ExampleLayout
          "Alfa.cf"
          ["Sorting.alfa"]
          alfaParserLayout
          alfaParser
          alfaPrinter
    , ("Cubicaltt" </>)
        <$> ExampleLayout
          "Cubicaltt.cf"
          ["Prelude.ctt"]
          cubicalttParserLayout
          cubicalttParser
          cubicalttPrinter
    ]
 where
  prefix file = "../../../../examples" </> file

-- Printers and parsers.

alfaParser :: String -> Err [Alfa.Abs.Decl]
alfaParser = Alfa.Par.pListDecl . Alfa.Par.myLexer
alfaParserLayout :: String -> Err [Alfa.Abs.Decl]
alfaParserLayout = Alfa.Par.pListDecl . Alfa.Layout.resolveLayout True . Alfa.Par.myLexer
alfaPrinter :: [Alfa.Abs.Decl] -> String
alfaPrinter = unpack . renderLazy . Alfa.Print.streamTree Alfa.Print.annToAnsiStyle

cParser :: String -> Err C.Abs.Program
cParser = C.Par.pProgram . C.Par.myLexer
cPrinter :: C.Abs.Program -> String
cPrinter = unpack . renderLazy . C.Print.streamTree C.Print.annToAnsiStyle

c4Parser :: String -> Err C4.Abs.Progr
c4Parser = C4.Par.pProgr . C4.Par.myLexer
c4Printer :: C4.Abs.Progr -> String
c4Printer = unpack . renderLazy . C4.Print.streamTree C4.Print.annToAnsiStyle

calcParser :: String -> Err Calc.Abs.Exp
calcParser = Calc.Par.pExp . Calc.Par.myLexer
calcPrinter :: Calc.Abs.Exp -> String
calcPrinter = unpack . renderLazy . Calc.Print.streamTree Calc.Print.annToAnsiStyle

cppParser :: String -> Err Cpp.Abs.Program
cppParser = Cpp.Par.pProgram . Cpp.Par.myLexer
cppPrinter :: Cpp.Abs.Program -> String
cppPrinter = unpack . renderLazy . Cpp.Print.streamTree Cpp.Print.annToAnsiStyle

cubicalttParser :: String -> Err Cubicaltt.Abs.Module
cubicalttParser = Cubicaltt.Par.pModule . Cubicaltt.Par.myLexer
cubicalttParserLayout :: String -> Err Cubicaltt.Abs.Module
cubicalttParserLayout = Cubicaltt.Par.pModule . Cubicaltt.Layout.resolveLayout False . Cubicaltt.Par.myLexer
cubicalttPrinter :: Cubicaltt.Abs.Module -> String
cubicalttPrinter = unpack . renderLazy . Cubicaltt.Print.streamTree Cubicaltt.Print.annToAnsiStyle

gfParser :: String -> Err GF.Abs.Grammar
gfParser = GF.Par.pGrammar . GF.Par.myLexer
gfPrinter :: GF.Abs.Grammar -> String
gfPrinter = unpack . renderLazy . GF.Print.streamTree GF.Print.annToAnsiStyle

hsCoreParser :: String -> Err Core.Abs.Module
hsCoreParser = Core.Par.pModule . Core.Par.myLexer
hsCorePrinter :: Core.Abs.Module -> String
hsCorePrinter = unpack . renderLazy . Core.Print.streamTree Core.Print.annToAnsiStyle

javaletteParser :: String -> Err JavaletteLight.Abs.Prog
javaletteParser = JavaletteLight.Par.pProg . JavaletteLight.Par.myLexer
javalettePrinter :: JavaletteLight.Abs.Prog -> String
javalettePrinter = unpack . renderLazy . JavaletteLight.Print.streamTree JavaletteLight.Print.annToAnsiStyle

lbnfParser :: String -> Err LBNF.Abs.Grammar
lbnfParser = LBNF.Par.pGrammar . LBNF.Par.myLexer
lbnfPrinter :: LBNF.Abs.Grammar -> String
lbnfPrinter = unpack . renderLazy . LBNF.Print.streamTree LBNF.Print.annToAnsiStyle

oclParser :: String -> Err OCL.Abs.OCLfile
oclParser = OCL.Par.pOCLfile . OCL.Par.myLexer
oclPrinter :: OCL.Abs.OCLfile -> String
oclPrinter = unpack . renderLazy . OCL.Print.streamTree OCL.Print.annToAnsiStyle

prologParser :: String -> Err Prolog.Abs.Database
prologParser = Prolog.Par.pDatabase . Prolog.Par.myLexer
prologPrinter :: Prolog.Abs.Database -> String
prologPrinter = unpack . renderLazy . Prolog.Print.streamTree Prolog.Print.annToAnsiStyle

type Err = Either String
