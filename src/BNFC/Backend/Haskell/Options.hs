module BNFC.Backend.Haskell.Options where

import BNFC.Prelude

import Options.Applicative

data HaskellBackendOptions = HaskellOpts
  { nameSpace   :: Maybe String
  , inDir       :: Bool
  , byteStrings :: Bool
  , textToken   :: Bool
  , stringToken :: Bool
  , functor     :: Bool
  , generic     :: Bool
  , xmlt        :: Bool
  , xml         :: Bool
  , agda        :: Bool
  }

haskellParser :: Parser HaskellBackendOptions
haskellParser = HaskellOpts
    <$> oNameSpace
    <*> oInDir
    <*> oByteStrings
    <*> oTextToken
    <*> oStringToken
    <*> oFunctor
    <*> oGeneric
    <*> oXml
    <*> oXmlt
    <*> oAgda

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

    -- bytestrings option
    oByteStrings =
      switch
          ( long "bytestrings"
         <> help "Use ByteString in Alex lexer." )

    -- text-token option
    oTextToken =
      switch
          ( long "text-token"
         <> help "Use Text in Alex lexer." )

    -- string-token options
    oStringToken =
      switch
          ( long "text-string"
         <> help "Use String in Alex lexer (default)." )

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
