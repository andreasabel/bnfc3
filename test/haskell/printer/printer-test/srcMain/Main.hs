{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE StandaloneDeriving #-}

module Main where

import Alfa.Abs
import Alfa.Print
import Alfa.Par

import C.Par
import C.Abs
import C.Print

import C4.Par
import C4.Abs
import C4.Print

import Calc.Par
import Calc.Abs
import Calc.Print

import Core.Par
import Core.Abs
import Core.Print

import Cpp.Par
import Cpp.Abs
import Cpp.Print

import Cubicaltt.Par
import Cubicaltt.Abs
import Cubicaltt.Print

import GF.Par
import GF.Abs
import GF.Print

import JavaletteLight.Par
import JavaletteLight.Abs
import JavaletteLight.Print

import LBNF.Par
import LBNF.Abs
import LBNF.Print

import OCL.Par
import OCL.Abs
import OCL.Print

import Prolog.Par
import Prolog.Abs
import Prolog.Print

import Test


import Data.Text.Lazy (unpack)

import Prettyprinter.Render.Text

import System.Exit (exitFailure)
import System.FilePath ((</>))


main :: IO ()
main = mapM_ runTestFunctor exampleGrammars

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

runTestFunctor :: Example FilePath -> IO ()
runTestFunctor (Example grammar examples parser printer) = do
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
        Right abs2 -> putStrLn $ "Test was SUCCESSFUL for " ++ grammar


data Example a = forall b . Eq b => Example
  { grammarFile   :: a
      -- ^ Name of the LBNF grammar file.
  , exampleInputs :: [a]
      -- ^ Files to test the generated parser with.
  , parsingFun :: String -> Either String b
      -- ^ Parsing function.
  , printingFun :: b -> String
      -- ^ Printing function.
  }

deriving instance Functor Example

exampleGrammars :: [Example FilePath]
exampleGrammars = map (fmap prefix)
  [ ("C"         </>) <$> Example "C.cf"         [ "Runtime.c", "Koe2.c", "Core.c" ] cParser cPrinter
  , ("C"         </>) <$> Example "C4.cf"        [ "Koe2.c" ] c4Parser c4Printer
  , ("Calc"      </>) <$> Example "Calc.cf"      [ "Example.calc" ] calcParser calcPrinter
  , ("Cpp"       </>) <$> Example "Cpp.cf"       [ "Example.cpp" ] cppParser cppPrinter 
  , ("GF"        </>) <$> Example "GF.cf"        [ "Example.gf"  ] gfParser gfPrinter
  , ("OCL"       </>) <$> Example "OCL.cf"       [ "Example.ocl" ] oclParser oclPrinter
  , ("Prolog"    </>) <$> Example "Prolog.cf"    [ "Small.pl", "Simpsons.pl" ] prologParser prologPrinter
  , ("Javalette" </>) <$> Example "Javalette.cf" [ "Koe.jll" ] javaletteParser javalettePrinter
  , ("LBNF"      </>) <$> Example "LBNF.cf"      [ "LBNF.cf" ] lbnfParser lbnfPrinter
  ]
  where
  prefix file = "../../../../examples" </> file

-- Printers and parsers.

cParser = C.Par.pProgram . C.Par.myLexer
cPrinter = unpack . renderLazy . C.Print.streamTree C.Print.annToAnsiStyle

c4Parser = C4.Par.pProgr . C4.Par.myLexer
c4Printer = unpack . renderLazy . C4.Print.streamTree C4.Print.annToAnsiStyle

calcParser = Calc.Par.pExp . Calc.Par.myLexer
calcPrinter = unpack . renderLazy . Calc.Print.streamTree Calc.Print.annToAnsiStyle

cppParser =  Cpp.Par.pProgram . Cpp.Par.myLexer
cppPrinter = unpack . renderLazy . Cpp.Print.streamTree Cpp.Print.annToAnsiStyle

gfParser = GF.Par.pGrammar . GF.Par.myLexer
gfPrinter = unpack . renderLazy . GF.Print.streamTree GF.Print.annToAnsiStyle

javaletteParser =JavaletteLight.Par.pProg . JavaletteLight.Par.myLexer
javalettePrinter = unpack . renderLazy . JavaletteLight.Print.streamTree JavaletteLight.Print.annToAnsiStyle

lbnfParser = LBNF.Par.pGrammar . LBNF.Par.myLexer
lbnfPrinter = unpack . renderLazy . LBNF.Print.streamTree LBNF.Print.annToAnsiStyle

oclParser = OCL.Par.pOCLfile . OCL.Par.myLexer
oclPrinter = unpack . renderLazy . OCL.Print.streamTree OCL.Print.annToAnsiStyle

prologParser = Prolog.Par.pDatabase . Prolog.Par.myLexer
prologPrinter = unpack . renderLazy . Prolog.Print.streamTree Prolog.Print.annToAnsiStyle
