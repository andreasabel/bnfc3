-- | Utilies for the Haskell lexer specification.

module BNFC.Backend.Haskell.Utilities.Lexer where

import BNFC.CF

import BNFC.Prelude

import qualified Data.Map    as Map
import           Data.String (fromString)

import Prettyprinter

-- | Token newtype for lexer specification generation.

data Token = Builtin BuiltinCat | Identifier | UserDefined String

tokenName :: Token -> Doc ()
tokenName (Builtin BString)  = fromString "TL"
tokenName (Builtin BInteger) = fromString "TI"
tokenName (Builtin BDouble)  = fromString "TD"
tokenName (Builtin BChar)    = fromString "TC"
tokenName Identifier         = fromString "TV"
tokenName (UserDefined s)    = fromString  s

tokenComment :: Token -> Doc ()
tokenComment (Builtin BString)  =
  fromString "                    -- ^ String literal."
tokenComment (Builtin BInteger) =
  fromString "                    -- ^ Integer literal."
tokenComment (Builtin BDouble)  =
  fromString "                    -- ^ Float literal."
tokenComment (Builtin BChar)    =
  fromString "                    -- ^ Character literal."
tokenComment Identifier         =
  fromString "                    -- ^ Identifier."
tokenComment (UserDefined _)    = emptyDoc

isUserDefined :: Token -> Bool
isUserDefined (Builtin _)     = False
isUserDefined Identifier      = False
isUserDefined (UserDefined _) = True


-- | How to represent token content in the Haskell backend?

data TokenText
  = StringToken      -- ^ Represent strings as @String@.
  | ByteStringToken  -- ^ Represent strings as @ByteString@.
  | TextToken        -- ^ Represent strings as @Data.Text@.
  deriving (Bounded , Enum, Eq, Ord, Show)

-- * Parameterization by 'TokenText'.

tokenTextImport :: TokenText -> Doc ()
tokenTextImport = \case
  StringToken     -> emptyDoc
  ByteStringToken -> fromString "import qualified Data.ByteString.Char8 as BS"
  TextToken       -> fromString "import qualified Data.Text"

tokenTextType :: TokenText -> Doc ()
tokenTextType = \case
  StringToken     -> fromString "String"
  ByteStringToken -> fromString "BS.ByteString"
  TextToken       -> fromString "Data.Text.Text"

tokenTextPack :: TokenText -> String -> String
tokenTextPack t s = case t of
  StringToken     -> fromString s
  ByteStringToken -> fromString $ "BS.pack " ++ s
  TextToken       -> fromString $ "Data.Text.pack " ++ s

tokenTextPackParens :: TokenText -> String -> Doc ()
tokenTextPackParens t s = case t of
  StringToken     -> fromString  s
  ByteStringToken -> parens $ fromString $ "BS.pack " ++ s
  TextToken       -> parens $ fromString $ "Data.Text.pack " ++ s

tokenTextUnpack :: TokenText -> String -> Doc ()
tokenTextUnpack t s = case t of
  StringToken     -> fromString s
  ByteStringToken -> parens $ fromString $ "BS.unpack " ++ s
  TextToken       -> parens $ fromString $ "Data.Text.unpack " ++ s

-- Andreas, 2020-10-08, issue #292:
-- Since the produced lexer for Haskell and Ocaml only recognizes ASCII identifiers,
-- but cfgKeywords also contains those using unicode characters,
-- we have to reclassify any keyword using non-ASCII characters
-- as symbol.
unicodeAndSymbols :: LBNF -> [String]
unicodeAndSymbols lbnf = keywords ++ symbols
  where
    -- keywords containing unicode characters
    keywords :: [String]
    keywords =
      toList . theKeyword
      <$>
      Map.keys
        (Map.filterWithKey
          -- does keyword contain unicode characters?
          (\k _ -> (not . all isAscii) (theKeyword k))
          (_lbnfKeywords lbnf))

    symbols :: [String]
    symbols = toList . theKeyword <$> Map.keys (_lbnfSymbols lbnf)

asciiKeywords :: LBNF -> [String]
asciiKeywords lbnf =
  toList . theKeyword
  <$>
  Map.keys
    (Map.filterWithKey (\k _-> all isAscii (theKeyword k)) (_lbnfKeywords lbnf))
