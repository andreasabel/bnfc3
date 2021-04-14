module BNFC.Backend.CommonInterface.ParserSpecification where

import BNFC.Prelude

data ParserSpecification = ParserSpec
  { header :: ()
  , declarations :: Declarations
  , parserRules :: ()
  , epilogue :: ()
  , error :: ()
  }

data Declarations = Decls
  { tokens :: ()
  , priority :: ()
  , associativity :: ()
  , types :: ()
  , symbols :: ()
  }
