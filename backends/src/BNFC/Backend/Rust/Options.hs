{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE TypeApplications #-}

module BNFC.Backend.Rust.Options where

import BNFC.Prelude
import Options.Applicative

import BNFC.Backend.Common.EnumOption

data RustBackendOptions = RustOpts
  { parserCrateName :: FilePath
  , testParserCrateName :: FilePath
  , floatRepr :: FloatRepr
  , intRepr :: IntRepr
  , noFlatAst :: Bool
  }

data FloatRepr = F32 | F64 deriving (Bounded, Enum, Eq, Ord)

instance Show FloatRepr where
  show F32 = "f32"
  show F64 = "f64"

instance ToText FloatRepr where
  toText F32 = "f32"
  toText F64 = "f64"

instance Read FloatRepr where
  readsPrec = genReadsPrec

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
  deriving (Bounded, Enum, Eq, Ord)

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

instance ToText IntRepr where
  toText ISize = "isize"
  toText I128 = "i128"
  toText I64 = "i64"
  toText I32 = "i32"
  toText I16 = "i16"
  toText I8 = "i8"
  toText USize = "usize"
  toText U128 = "u128"
  toText U64 = "u64"
  toText U32 = "u32"
  toText U16 = "u16"
  toText U8 = "u8"

instance Read IntRepr where
  readsPrec = genReadsPrec

rustOptionsParser :: Parser RustBackendOptions
rustOptionsParser = RustOpts <$> oParserCrateName <*> oTestParserCrateName <*> oFloatRepr <*> oIntRepr <*> oNoFlatAst
 where
  oParserCrateName =
    strOption
      ( long "crate"
          <> value "parser"
          <> help "Create the parser in a crate named CRATE. Default: 'parser'"
          <> metavar "CRATE"
      )

  oTestParserCrateName =
    strOption
      ( long "test-crate"
          <> value "parser-test"
          <> help "Create the test parser in a crate named CRATE. Default: 'parser-test'"
          <> metavar "CRATE"
      )

  oFloatRepr =
    readOption
      ( long "float"
          <> value F64
          <> short 'f'
          <> help
            ( "The Rust representation for the built-in type Double. Default: f64. One of "
                <> allOptions @FloatRepr
            )
          <> metavar "REPR"
      )

  oIntRepr =
    readOption
      ( long "integer"
          <> value USize
          <> short 'i'
          <> help
            ( "The Rust representation for the built-in type Integer. Default: usize. One of "
                <> allOptions @IntRepr
            )
          <> metavar "REPR"
      )

  oNoFlatAst = switch (long "no-flat-ast" <> help "Disable flattened representation of AST")
