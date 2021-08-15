module BNFC.Backend.Haskell.InitState where

import BNFC.CF

import BNFC.Backend.Haskell.Options
import BNFC.Backend.Haskell.State

import BNFC.Backend.Haskell.Utilities.InitState
import BNFC.Backend.Haskell.Utilities.Lexer
import BNFC.Backend.Haskell.Utilities.ReservedWords

import BNFC.Options.GlobalOptions

import BNFC.Prelude

import BNFC.Utils.Panic

import Control.Monad.Except

import qualified Data.Map as Map

-- avoid reserved words for categories, labels, tokens.

haskellInitState :: LBNF -> GlobalOptions -> HaskellBackendOptions -> Except String HaskellBackendState
haskellInitState lbnf globalOpts hsOpts = do
  hsChecks lbnf hsOpts
  return $
    HaskellSt
      globalOpts
      hsOpts
      (getTokens lbnf)
      (mkTokenText hsOpts)
      (processRules (toList <$> Map.keys (_lbnfFunctions lbnf)) (_lbnfASTRulesAP lbnf))
      (sortFunctions (_lbnfFunctions  lbnf))
      (sortTokens (_lbnfTokenDefs lbnf))

mkTokenText :: HaskellBackendOptions -> TokenText
mkTokenText (HaskellOpts _ False False True _ _ _ _ _ _)  = StringToken
mkTokenText (HaskellOpts _ True  False False _ _ _ _ _ _) = ByteStringToken
mkTokenText (HaskellOpts _ False True  False _ _ _ _ _ _) = TextToken
mkTokenText (HaskellOpts _ False False False _ _ _ _ _ _) = StringToken
mkTokenText HaskellOpts {}                                =
  panic "Only one token representation flag can be chosen"

-- | Checks specific of the Haskell language.
hsChecks :: LBNF -> HaskellBackendOptions -> Except String ()
hsChecks lbnf hsOpts = do
  when layoutsAreUsed $
    -- A grammar that uses layout needs to contain symbols { } ;
    unless
        ( null missingLayoutSymbols )
        $ throwError $ unwords $
          "ERROR: the grammar uses layout, but does not mention symbols"
            : missingLayoutSymbols
  -- At most one between the "bytestrings", "text-token" and "string-token" flags
  -- can be "True".
  unless
    (atMostOneFlag (byteStrings hsOpts) (textToken hsOpts) (stringToken hsOpts)) $
    throwError "ERROR: at most one between the bytestrings, text-token and string-token flags can be chosen"
  where

    atMostOneFlag :: Bool -> Bool -> Bool -> Bool
    atMostOneFlag True  False False  = True
    atMostOneFlag False True  False  = True
    atMostOneFlag False False True   = True
    atMostOneFlag False False False  = True
    atMostOneFlag _     _     _      = False

    layoutsAreUsed :: Bool
    layoutsAreUsed =
      isJust (_lbnfLayoutTop lbnf)
      ||
      Map.null (_lbnfLayoutStart lbnf)
      ||
      Map.null (_lbnfLayoutStop lbnf)

    layoutSymbols :: [String]
    layoutSymbols =
      if Map.null (_lbnfLayoutStart lbnf) && Map.null (_lbnfLayoutStop lbnf)
      then [";"]
      else [";", "{", "}" ]

    missingLayoutSymbols :: [String]
    missingLayoutSymbols = filter (`notElem` symbols) layoutSymbols

    symbols :: [String]
    symbols = toList . theKeyword <$> Map.keys (_lbnfSymbols lbnf)
