module BNFC.Backend.Haskell.Options where

import BNFC.Prelude hiding (option)

import Data.List (intercalate)

import Options.Applicative

data HaskellBackendOptions = HaskellOpts
  { nameSpace   :: Maybe String
  , inDir       :: Bool
  , tokenText   :: TokenText
  , functor     :: Bool
  , generic     :: Bool
  , xmlt        :: Bool
  , xml         :: Bool
  , agda        :: Bool
  , gadt        :: Bool
  }

haskellOptionsParser :: Parser HaskellBackendOptions
haskellOptionsParser = HaskellOpts
    <$> oNameSpace
    <*> oInDir
    <*> oTokenText
    <*> oFunctor
    <*> oGeneric
    <*> oXml
    <*> oXmlt
    <*> oAgda
    <*> oGadt

  where

    -- name-space option
    oNameSpace =
      optional $
      strOption
          ( short 'p'
          <> long "name-space"
          <> help "Prepend NAMESPACE to the package/module name."
          <> metavar "NAMESPACE")

    -- inDir option
    oInDir =
      switch
          ( short 'd'
         <> help "Put Haskell code in modules LANG.* instead of LANG* (recommended)." )

    -- tokenText option
    oTokenText =
      option tokenTextReader
          ( long "token-text"
         <> value StringToken
         <> showDefaultWith showTokenText
         <> metavar "TYPE"
         <> help ("How to represent token content in the Haskell backend ("
          ++ intercalate ", " (map showTokenText [minBound..maxBound]) ++ ")"))

    -- functor option
    oFunctor =
      switch
          ( long "functor"
         <> help "Make the AST a functor and use it to store the position of the nodes." )

    -- generic option
    oGeneric =
      switch
          ( long "generic"
         <> help "Derive Data, Generic, and Typeable instances for AST types." )

    -- xml option
    oXml =
      switch
          ( long "xml"
         <> help "Also generate a DTD and an XML printer." )

    -- xmlt option
    oXmlt =
      switch
          ( long "xmlt"
         <> help "DTD and an XML printer, another encoding." )

    -- agda option
    oAgda =
      switch
          ( long "agda"
         <> help "Also generate Agda bindings for the abstract syntax." )

    -- gadt option
    oGadt =
      switch
          ( long "gadt"
         <> help "Output Haskell code which uses GADTs." )

tokenTextReader :: ReadM TokenText
tokenTextReader = maybeReader $ \case
  "string"     -> Just StringToken
  "bytestring" -> Just ByteStringToken
  "text"       -> Just TextToken
  _            -> Nothing

showTokenText :: TokenText -> String
showTokenText = \case
  StringToken     -> "string"
  ByteStringToken -> "bytestring"
  TextToken       -> "text"

-- | How to represent token content in the Haskell backend?

data TokenText
  = StringToken      -- ^ Represent strings as @String@.
  | ByteStringToken  -- ^ Represent strings as @ByteString@.
  | TextToken        -- ^ Represent strings as @Data.Text@.
  deriving (Bounded , Enum, Eq, Ord, Show)
