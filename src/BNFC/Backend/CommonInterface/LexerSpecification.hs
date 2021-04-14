module BNFC.Backend.CommonInterface.LexerSpecification where

import BNFC.Prelude

data LexerSpecification = LexerSpec
  { options :: [String]
  , userCode :: String
  , macros :: ()
  , definitions :: Definitions
  , lexerRules :: ()
  , regex :: ()
  }

data Definitions = Defs
  {}
