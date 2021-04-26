module BNFC.Backend.CommonInterface.ParserSpecification where

import BNFC.CF

import BNFC.Prelude

data ParserSpecification headeropts declsopts rulesopts = ParserSpec
  { header :: headeropts -> String
  , declarations :: declsopts -> String
  , parserRules :: rulesopts -> [ParserRule]
  , tokensSpec :: TokenDefs -> KeywordUses -> String
  , error :: String -> String
  , footer :: Maybe String
  }

type ParserRule = (Lhs,[(Pattern,Action)])

type Lhs = Cat

type Pattern = String

type Action = String
