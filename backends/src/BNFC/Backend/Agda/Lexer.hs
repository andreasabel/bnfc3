module BNFC.Backend.Agda.Lexer where

import BNFC.CF
import BNFC.Interface
import BNFC.Prelude

import BNFC.Backend.Agda.Options
import BNFC.Backend.Agda.State
import BNFC.Backend.Agda.Utilities.Utils (AgdaConstraint)
import BNFC.Backend.Haskell.Layout (cf2layout)
import BNFC.Backend.Haskell.Lexer (cf2lexer)
import BNFC.Backend.Haskell.Options (TokenText (..))
import BNFC.Backend.Haskell.Utilities.Utils

agdaLexer
  :: AgdaConstraint b
  => BackendExec b FileOutputs
agdaLexer = do
  lbnf <- asks envLbnf
  st <- get
  let cfName = takeBaseName $ optInput $ globalOpt st
      inDirectory = inDir $ agdaOpts st
      nSpace = nameSpace $ agdaOpts st
      toks = lexerParserTokens st
      lexerSpecification = cf2lexer lbnf cfName inDirectory nSpace TextToken toks
      layout = cf2layout lbnf cfName inDirectory nSpace
  return
    $ if layoutsAreUsed lbnf
      then
        FileContents (mkFilePath inDirectory nSpace cfName "Lex" "x") (pack lexerSpecification)
          : [FileContents (mkFilePath inDirectory nSpace cfName "Layout" "hs") (pack layout)]
      else [FileContents (mkFilePath inDirectory nSpace cfName "Lex" "x") (pack lexerSpecification)]
