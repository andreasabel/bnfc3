{-# LANGUAGE DeriveFunctor #-}

module Main where

import Data.Text       (pack)

import Shelly          (Sh, shelly, absPath, cd, cmd)

import System.FilePath (takeBaseName, (</>))

main :: IO ()
main = shelly $ mapM_ runTest exampleGrammars

-- test Makefile and parser test.
runTest :: Example FilePath -> Sh ()
runTest (Example grammar examples) = do
  let grammarName = takeBaseName grammar
      makefileDir = "files" </> grammarName
  cd makefileDir
  cmd "make"
  cd grammarName
  exec <- absPath "Test"
  cmd exec (map pack examples)
  cd ".."
  cmd "make" [ "distclean" ]
  cd "../.."


data Example a = Example
  { grammarFile   :: a
      -- ^ Name of the LBNF grammar file.
  , exampleInputs :: [a]
      -- ^ Files to test the generated parser with.
  }
  deriving Functor

exampleGrammars :: [Example FilePath]
exampleGrammars = map (fmap prefix)
  [ ("Alfa"         </>) <$> Example "Alfa.cf" [ "Sorting.alfa" ]
  , ("C"            </>) <$> Example "C.cf" [ "Runtime.c", "Koe2.c", "Core.c" ]
  , ("C"            </>) <$> Example "C4.cf" [ "Koe2.c" ]
  , ("Calc"         </>) <$> Example "Calc.cf" [ "Example.calc" ]
  , ("Haskell-core" </>) <$> Example "Core.cf" [ "AbsCore.hcr" ]
  , ("Cpp"          </>) <$> Example "Cpp.cf" [ "Example.cpp" ]
  , ("Cubicaltt"    </>) <$> Example "Cubicaltt.cf" [ "Prelude.ctt" ]
  , ("GF"           </>) <$> Example "GF.cf" [ "Example.gf"  ]
  , ("OCL"          </>) <$> Example "OCL.cf" [ "Example.ocl" ]
  , ("Prolog"       </>) <$> Example "Prolog.cf" [ "Small.pl", "Simpsons.pl" ]
  , ("Javalette"    </>) <$> Example "JavaletteLight.cf" [ "Koe.jll" ]
  , ("LBNF"         </>) <$> Example "LBNF.cf" [ "LBNF.cf" ]
  ]
  where
  prefix file = "../../../../../../../examples" </> file
