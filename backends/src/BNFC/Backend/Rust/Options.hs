{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE TypeApplications #-}

module BNFC.Backend.Rust.Options where

import BNFC.Prelude
import Data.Map qualified as Map
import Options.Applicative
import Text.ParserCombinators.ReadP (choice, string)
import Text.Read (ReadPrec, lift, readMaybe)

data RustBackendOptions = RustOpts
  { parserCrateName :: Text
  , testParserCrateName :: Text
  , floatRepr :: FloatRepr
  , intRepr :: IntRepr
  }

data FloatRepr = F32 | F64 deriving (Bounded, Enum)

instance Show FloatRepr where
  show F32 = "f32"
  show F64 = "f64"

instance Read FloatRepr where
  readsPrec = deriveRead

-- new style: readPrec = deriveRead2

data IntRepr
  = ISize
  | I128
  | I64
  | I32
  | I16
  | I8
  | USize
  | U128
  | U64
  | U32
  | U16
  | U8
  deriving (Bounded, Enum)

instance Show IntRepr where
  show ISize = "isize"
  show I128 = "i128"
  show I64 = "i64"
  show I32 = "i32"
  show I16 = "i16"
  show I8 = "i8"
  show USize = "usize"
  show U128 = "u128"
  show U64 = "u64"
  show U32 = "u32"
  show U16 = "u16"
  show U8 = "u8"

instance Read IntRepr where
  readsPrec = deriveRead

-- new style: readPrec = deriveRead2

deriveRead :: forall a. (Bounded a, Enum a, Show a) => Int -> ReadS a
deriveRead _ s = case Map.lookup s items of
  Just x -> [(x, s)]
  Nothing -> []
 where
  items = Map.fromList (map (\x -> (show x, x)) allValues)

deriveRead2 :: forall a. (Bounded a, Enum a, Show a) => ReadPrec a
deriveRead2 = Text.Read.lift . choice $ (map (\x -> string (show x) >> pure x) allValues)

allValues :: (Bounded a, Enum a) => [a]
allValues = enumFrom minBound

rustOptionsParser :: Parser RustBackendOptions
rustOptionsParser = RustOpts <$> oParserCrateName <*> oTestParserCrateName <*> oFloatRepr <*> oIntRepr
 where
  withDefault :: a -> Parser a -> Parser a
  withDefault a p = fromMaybe a <$> optional p

  withRead :: forall a. (Bounded a, Enum a, Read a, Show a) => ReadM a
  withRead = (readMaybe <$> str) >>= maybe (readerError ("must be one of " <> allOptions @a)) return

  allOptions :: forall a. (Bounded a, Enum a, Show a) => String
  allOptions = foldl folder (show a) as
   where
    (a : as) = allValues @a
    folder msg item = msg <> ", " <> show item

  oParserCrateName =
    withDefault
      "parser"
      ( strOption
          ( long "crate"
              <> help "Create the parser in a crate named CRATE. Default: 'parser'"
              <> metavar "CRATE"
          )
      )

  oTestParserCrateName =
    withDefault "parser-test"
      $ strOption
        ( long "test-crate"
            <> help "Create the test parser in a crate named CRATE. Default: 'parser-test'"
            <> metavar "CRATE"
        )

  oFloatRepr =
    withDefault F64
      $ option
        withRead
        ( long "float"
            <> short 'f'
            <> help ("The Rust representation for the built-in type Double. One of " <> allOptions @FloatRepr)
            <> metavar "REPR"
        )

  oIntRepr =
    withDefault ISize
      $ option
        withRead
        ( long "integer"
            <> short 'i'
            <> help ("The Rust representation for the built-in type Integer. One of " <> allOptions @IntRepr)
            <> metavar "REPR"
        )
