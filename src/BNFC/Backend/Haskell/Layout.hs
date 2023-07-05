{-# LANGUAGE OverloadedStrings #-}

module BNFC.Backend.Haskell.Layout (cf2layout, haskellLayout) where

import BNFC.Prelude

import BNFC.CF
import BNFC.Types.Position
    ( WithPosition(..) )

import BNFC.Backend.CommonInterface.Backend
import BNFC.Backend.Common.Utils as Utils

import BNFC.Backend.Haskell.Options
import BNFC.Backend.Haskell.State
import BNFC.Backend.Haskell.Utilities.Utils

import BNFC.Options.GlobalOptions

import qualified Data.Map        as Map

haskellLayout :: LBNF -> State HaskellBackendState Result
haskellLayout lbnf = do
  st <- get
  let
    cfName      = takeBaseName $ optInput $ globalOpt st
    inDirectory = inDir $ haskellOpts st
    nSpace      = nameSpace $ haskellOpts st
    layout      = cf2layout lbnf cfName inDirectory nSpace
  return [(mkFilePath inDirectory nSpace cfName "Layout" "hs", layout)]

cf2layout :: LBNF -> String -> Bool -> Maybe String -> String
cf2layout lbnf cfName inDir nameSpace =
  docToString defaultLayoutOptions $ cf2doc lbnf cfName inDir nameSpace

cf2doc :: LBNF -> String -> Bool -> Maybe String -> Doc ()
cf2doc lbnf cfName inDir nameSpace = paragraphs
  [ prologue layoutModule lexModule
  , restOfLayout lbnf
  ]

  where

    layoutModule = mkModule inDir nameSpace cfName "Layout"
    lexModule = mkModule inDir nameSpace cfName "Lex"

prologue :: ModuleName -> ModuleName -> Doc ()
prologue layutModule lexModule = vsep
  [ "{-# OPTIONS_GHC -fno-warn-incomplete-patterns #-}"
  , emptyDoc
  , "{-# LANGUAGE LambdaCase #-}"
  , "{-# LANGUAGE MultiWayIf #-}"
  , emptyDoc
  , "module" <+> fromString layutModule <+> "where"
  , emptyDoc
  , "import Prelude"
  , "import Data.Maybe (isJust, fromMaybe)"
  , "import Data.List (find)"
  , "import Data.List.NonEmpty (NonEmpty (..))"
  , emptyDoc
  , "import" <+> fromString lexModule
  , "  ( Posn(..), Tok(..), Token(..), TokSymbol(..)"
  , "  , mkPosToken, prToken, tokenLineCol, tokenPosn, tokenText"
  , "  )"
  ]

restOfLayout :: LBNF -> Doc ()
restOfLayout lbnf = vsep
  [ "-- | Layout tokens"
  , layoutSymbols
  , emptyDoc
  , "-- | Generate layout token at the position after given token"
  , "indent, dedent, newline :: Token -> Token"
  , "indent  = posToken indent'  . nextPos"
  , "dedent  = posToken dedent'  . nextPos"
  , "newline = posToken newline' . nextPos"
  , emptyDoc
  , "-- Block delimiters"
  , emptyDoc
  , "-- | Delimiters"
  , "data Ds = Ds { "
  , "    start :: TokSymbol, -- ^ Start token"
  , "    stop  :: TokSymbol  -- ^ Stop token"
  , "  }"
  , emptyDoc
  , "-- | Optional delimiters"
  , "data OptDs = OptDs {"
  , "    optStart :: Maybe TokSymbol, -- ^ Optional start token"
  , "    optStop  :: Maybe TokSymbol  -- ^ Optional stop token"
  , "  }"
  , emptyDoc
  , "-- | Block stack"
  , emptyDoc
  , "type Column = Int"
  , emptyDoc
  , "data Block"
  , "  = LBlock Column OptDs -- ^ Layout-sensitive block with its offside line and optional delimiters"
  , "  | EBlock Ds           -- ^ Layout-escaped block with its delimiters"
  , emptyDoc
  , "-- | Non-empty block stack"
  , "data BlockStack"
  , "  = LBottom Column          -- ^ Bottom layout block with its offside line"
  , "  | EBottom                 -- ^ Bottom escaped block"
  , "  | (:~) Block BlockStack   -- ^ Topmost block of stack and rest of stack"
  , emptyDoc
  , "-- | Check if the current block, i.e. topmost block of block stack, is an escaped block."
  , "inEscaped :: BlockStack -> Bool "
  , "inEscaped = \\case"
  , "  (EBottom)         -> True"
  , "  ((EBlock _) :~ _) -> True"
  , "  _                 -> False"
  , emptyDoc
  , "-- | Offside line of current block, i.e. topmost block of block stack."
  , "--    Nothing if in an escaped block."
  , "offsideLine :: BlockStack -> Maybe Column"
  , "offsideLine = \\case"
  , "  ((LBlock c _) :~ _) -> Just c"
  , "  (LBottom c)         -> Just c"
  , "  _                   -> Nothing"
  , emptyDoc
  , "-- | Layout block delimiters"
  , layoutDelimiters
  , emptyDoc
  , "-- | Get layout delimiters where given token is start token, if such delimiters exist."
  , "getLayoutDelimiters :: Token -> Maybe OptDs"
  , "getLayoutDelimiters t = find (maybe False (t `is`) . optStart) layoutDelimiters"
  , emptyDoc
  , "-- | Line joining tokens"
  , lineJoiners
  , emptyDoc
  , "-- | Check if a token is a line joining token"
  , "isLineJoiner :: Token -> Bool"
  , "isLineJoiner = isTokenIn lineJoiners"
  , emptyDoc
  , "-- | Layout-escaped block delimiters"
  , escapeDelimiters
  , emptyDoc
  , "-- | Get escape delimiters where given token is start token, if such delimiters exist."
  , "getEscapeDelimiters :: Token -> Maybe Ds"
  , "getEscapeDelimiters t = find ((t `is`) . start) escapeDelimiters"
  , emptyDoc
  -------------------------------------------
  , "-- Layout resolution"
  , emptyDoc
  , "-- | Insert layout tokens in token stream representing the layout syntax."
  , "resolveLayout"
  , "  :: [Token]    -- ^ Token stream before layout resolution"
  , "  -> [Token]    -- ^ Token stream after layout resolution"
  , if isJust $ _lbnfLayoutTop lbnf
    then vsep
      [ "resolveLayout ts = resolve Nothing ts EBottom" ]
    else vsep
      [ "resolveLayout ts = resolve Nothing ts $ LBottom 1" ]
  , "  where"
  , "    -- | Insert layout tokens in token stream representing the layout syntax"
  , "    --   based on the currently inspected token, the token following it and the block stack."
  , "    resolve "
  , "      :: Maybe Token    -- ^ Inspected token in token stream"
  , "      -> [Token]        -- ^ Remaining token stream"
  , "      -> BlockStack     -- ^ Block stack"
  , "      -> [Token]        -- ^ Resulting token stream"
  , emptyDoc
  , "    -- Empty token stream"
  , "    resolve Nothing [] _ = []"
  , emptyDoc
  , "    -- End of token stream"
  , "    resolve (Just t) [] bls"
  , "      -- t is a layout start token, insert layout tokens representing an empty block"
  , "      | isJust $ getLayoutDelimiters t ="
  , "          t : newline t : indent t : dedent t : (fst $ closeAll t bls)"
  , "      | otherwise ="
  , "          let (lts, bls') = fromMaybe ([], bls) (stopToken t bls) in"
  , "          if inEscaped bls'"
  , "            -- if t is a stop token for a block on the stack, close blocks and insert dedents"
  , "            -- before t for closed layout blocks. Then, close remaining blocks and insert dedents"
  , "            -- after t for closed layout blocks."
  , "            then lts ++ t : (fst $ closeAll t bls')"
  , "            -- if t is a stop token for a block on the stack, close blocks and insert dedents"
  , "            -- before t for closed layout blocks. Insert a newline token after t marking the" 
  , "            -- end of the constituent. Then, close remaining blocks and insert dedents for"
  , "            -- closed layout blocks."
  , "            else lts ++ t : newline t : (fst $ closeAll t bls')"
  , emptyDoc
  , "    -- Beginning of token stream"
  , "    resolve Nothing (t' : ts) bls ="
  , "      if maybe False (< col t') (offsideLine bls)"
  , "        -- In layout block and t' is indented past the offside line,"
  , "        -- open new layout block without delimiters"
  , "        then let bls' = (LBlock (col t') (OptDs Nothing Nothing) :~ bls) in"
  , "             indent t' : resolve (Just t') ts bls'"
  , "        else resolve (Just t') ts bls"
  , emptyDoc
  , "    -- Arbitrary token in token stream"
  , "    resolve (Just t) tks@(t' : ts) bls ="
  , "      case stopToken t bls of"
  , "        -- t is a stop token,"
  , "        -- insert layout tokens and resolve t for layout block-specific syntax with updated block stack"
  , "        Just (lts, bls') -> lts ++ resolveL t (t' :| ts) bls'"
  , emptyDoc
  , "        _ -> case startToken t t' bls of"
  , "          -- t is a start token, insert layout tokens after t and resolve remaining token stream"
  , "          Just (lts, bls') -> t : lts ++ resolve (Just t') ts bls'"
  , emptyDoc
  , "          -- Resolve for layout block-specific syntax"
  , "          _ -> resolveL t (t' :| ts) bls"
  , emptyDoc
  , "    -- | Insert layout tokens in token stream representing layout block-specific syntax."
  , "    resolveL "
  , "      :: Token          -- ^ Inspected token in token stream"
  , "      -> NonEmpty Token -- ^ Remaining token stream"
  , "      -> BlockStack     -- ^ Block stack"
  , "      -> [Token]        -- ^ Resulting token stream"
  , emptyDoc
  , "    resolveL t (t' :| ts) bls"
  , emptyDoc
  , "      -- In escaped block, resolve remaining token stream"
  , "      | inEscaped bls = t : resolve (Just t') ts bls"
  , emptyDoc
  , "      -- Last token on line"
  , "      -- t is line joining token, omit t from token stream and resolve remaining token stream"
  , "      | line t < line t', isLineJoiner t ="
  , "          resolve (Just t') ts bls"
  , "      -- Insert layout tokens after t and resolve remaining token stream with possibly updated block stack"
  , "      | line t < line t' ="
  , "          let (lts, bls') = lineBreak t t' bls"
  , "           in t : lts ++ resolve (Just t') ts bls'"
  , emptyDoc
  , "      | otherwise ="
  , "          case upcomingStopToken t t' bls of"
  , "            -- Upcoming stop token, insert layout tokens after t and resolve remaining token stream"
  , "            Just (lts, _) -> t : lts ++ resolve (Just t') ts bls"
  , "            -- No layout action on token, resolve remaining token stream"
  , "            _ -> t : resolve (Just t') ts bls"
  , emptyDoc
  , "-- | Close block(s) if t is a stop token for the uppermost escaped block on the stack,"
  , "--   or a layout block above it."
  , "stopToken"
  , "  :: Token                       -- ^ Inspected token"
  , "  -> BlockStack                  -- ^ Block stack"
  , "  -> Maybe ([Token], BlockStack) -- ^ Layout tokens and updated block stack, if any"
  , "-- In escape block, close block if t is the stop token for current block"
  , "-- Otherwise, return Nothing since an escaped block must be closed by its stop token"
  , "stopToken t ((EBlock ds) :~ bs)"
  , "  | t `is` stop ds = Just ([], bs)"
  , "  | otherwise      = Nothing"
  , "-- In layout block, close block if t is the stop token for current block"
  , "-- Otherwise, recursively check if t is the stop token for blocks below it in the block stack"
  , "stopToken t ((LBlock _ ds) :~ bs) ="
  , "  case optStop ds of"
  , "    Just stop ->"
  , "      if t `is` stop"
  , "        then Just ([dedent t], bs)"
  , "        else propagate"
  , "    _ -> propagate"
  , "    where propagate = stopToken t bs >>= (\\(lts, bls) -> Just (lts ++ [dedent t], bls))"
  , "-- Bottom block, can't be closed"
  , "stopToken _ _ = Nothing"
  , emptyDoc
  , "-- | Mark end of preceding constituent with newline token if the upcoming token, t', is a stop token."
  , "upcomingStopToken"
  , "  :: Token                       -- ^ Inspected token"
  , "  -> Token                       -- ^ Upcoming token"
  , "  -> BlockStack                  -- ^ Block stack"
  , "  -> Maybe ([Token], BlockStack) -- ^ Layout tokens and updated block stack, if any"
  , "upcomingStopToken t t' bls ="
  , "  stopToken t' bls >>= (\\_ -> Just ([newline t], bls))"
  , emptyDoc
  , "-- | Open a block if t is a start token."
  , "startToken "
  , "  :: Token                       -- ^ Inspected token"
  , "  -> Token                       -- ^ Upcoming token"
  , "  -> BlockStack                  -- ^ Block stack"
  , "  -> Maybe ([Token], BlockStack) -- ^ Layout tokens and updated block stack, if any"
  , "startToken t t' bls ="
  , "  case openEBlockToken t bls of"
  , "    -- Open escaped block"
  , "    Just (lts, bls') -> Just (lts, bls')"
  , "    _ -> openLBlockToken t t' bls"
  , "        -- Open layout block"
  , "        >>= \\(lts, bls') ->"
  , "          if line t == line t'"
  , "            then Just (lts, bls')"
  , "            -- t' on new line may close the newly opened block and layout blocks below it on the stack"
  , "            else let (dedents, bls'') = closeBlocks t' bls'"
  , "                 in Just (newline t : lts ++ dedents, bls'')"
  , emptyDoc
  , "-- | Take approapriate action on line break, if in a layout block."
  , "lineBreak"
  , "  :: Token                       -- ^ Inspected token"
  , "  -> Token                       -- ^ Upcoming token"
  , "  -> BlockStack                  -- ^ Block stack"
  , "  -> ([Token], BlockStack)       -- ^ Layout tokens and updated block stack"
  , "lineBreak t t' bls ="
  , "  case offsideLine bls of"
  , "    -- In escaped block, don't act on line break"
  , "    Nothing -> ([], bls)"
  , "    -- In layout block, compare t''s column to the block's offside line and take approapriate action"
  , "    Just c -> if"
  , if isJust $ _lbnfLayoutOffside lbnf
    then vsep
      [ "        -- Continue constituent on previous line by the offside rule"
      , "        | c < col t' -> ([], bls)"
      ]
    else vsep
      [ "        -- Open new layout block without delimiters"
      , "        | c < col t' -> openLBlockIndent t t' bls"
      ]
  , "        -- End constituent on previous line"
  , "        | c == col t' -> ([newline t], bls)"
  , "        -- End constituent on previous line and close blocks"
  , "        | otherwise -> (newline t : lts, bls')"
  , "          where (lts, bls') = closeBlocks t' bls"
  , emptyDoc
  , "-- Block stack operations"
  , emptyDoc
  , "-- | Open a layout block with t''s column as offside line."
  , "--   The block is opened by indentation and has no delimiters."
  , "openLBlockIndent"
  , "  :: Token                 -- ^ Inspected token"
  , "  -> Token                 -- ^ Upcoming token"
  , "  -> BlockStack            -- ^ Block stack"
  , "  -> ([Token], BlockStack) -- ^ Layout tokens and updated block stack, if any"
  , "openLBlockIndent t t' bls = ([newline t, indent t], LBlock (col t') (OptDs Nothing Nothing) :~ bls)"
  , emptyDoc
  , "-- | Open a layout block with t''s column as offside line if t is a layout start token"
  , "--   and t' is not a start token."
  , "openLBlockToken"
  , "  :: Token                       -- ^ Inspected token"
  , "  -> Token                       -- ^ Upcoming token"
  , "  -> BlockStack                  -- ^ Block stack"
  , "  -> Maybe ([Token], BlockStack) -- ^ Layout tokens and updated block stack, if any"
  , "openLBlockToken t t' bls ="
  , "  getLayoutDelimiters t"
  , "    >>= ( \\ds -> case (getLayoutDelimiters t', getEscapeDelimiters t') of"
  , "      (Nothing, Nothing) ->"
  , "        if maybe True (< col t') (offsideLine bls)"
  , "          -- New layout block"
  , "          then Just ([indent t], LBlock (col t') ds :~ bls)"
  , "          -- Empty block"
  , "          else Just ([indent t, dedent t], bls)"
  , "      -- Stacked start tokens, the last of them will open a block"
  , "      _ -> Just ([], bls)"
  , "        )"
  , emptyDoc
  , "-- | Open an escaped layout block if t is an escape start token."
  , "openEBlockToken"
  , "  :: Token                       -- ^ Inspected token"
  , "  -> BlockStack                  -- ^ Block stack"
  , "  -> Maybe ([Token], BlockStack) -- ^ Layout tokens and updated block stack, if any"
  , "openEBlockToken t bls = getEscapeDelimiters t >>= (\\ds -> Just ([], EBlock ds :~ bls))"
  , emptyDoc
  , "-- | Close blocks whose offside line is to the right of t's column."
  , "closeBlocks"
  , "  :: Token                 -- ^ Inspected token"
  , "  -> BlockStack            -- ^ Block stack"
  , "  -> ([Token], BlockStack) -- ^ Layout tokens and updated block stack, if any"
  , "-- In layout block"
  , "closeBlocks t bls@((LBlock c _) :~ bs)"
  , "  -- t is offside, close current block"
  , "  -- Recursively close the layout blocks in block stack whose offside lines are to the right of t's column"
  , "  | col t < c = (dedent t : dedents, bls')"
  , "  | otherwise = ([], bls)"
  , "                where (dedents, bls') = closeBlocks t bs"
  , "-- In escaped block, cannot be closed by layout"
  , "closeBlocks _ bls = ([], bls)"
  , emptyDoc
  , "-- | Close all blocks except toplevel block."
  , "closeAll"
  , "  :: Token                 -- ^ Inspected token"
  , "  -> BlockStack            -- ^ Block stack"
  , "  -> ([Token], BlockStack) -- ^ Layout tokens and updated block stack, if any"
  , "closeAll t bls@((LBlock c _) :~ bs) = (dedent t : dedents, bls')"
  , "                                    where (dedents, bls') = closeAll t bs"
  , "closeAll t bls@((EBlock _) :~ bs) = closeAll t bs"
  , "-- Bottom block, can't be closed"
  , "closeAll _ bls = ([], bls)"
  , emptyDoc
  , "-- Token information and generation"
  , emptyDoc
  , "-- | Get the line number of a token."
  , "line :: Token -> Int"
  , "line = fst . tokenLineCol"
  , emptyDoc
  , "-- | Get the column number of a token."
  , "col :: Token -> Int"
  , "col = snd . tokenLineCol"
  , emptyDoc
  , "-- | Equality between token and toksymbol w.r.t. token text."
  , "is :: Token -> TokSymbol -> Bool"
  , "is t s = tokenText t == tsText s"
  , emptyDoc
  , "-- | Check if token is one of the given toksymbols."
  , "isTokenIn :: [TokSymbol] -> Token -> Bool"
  , "isTokenIn ts = \\case"
  , "  PT _ (TK t) -> t `elem` ts"
  , "  _ -> False"
  , emptyDoc
  , "-- | Get the position immediately to the right of the given token."
  , "--   If no token is given, gets the first position in the file."
  , "afterPrev :: Maybe Token -> Posn"
  , "afterPrev = maybe (Pn 0 1 1) nextPos"
  , emptyDoc
  , "-- | Get the position immediately to the right of the given token."
  , "nextPos :: Token -> Posn"
  , "nextPos t = Pn (g + s) l (c + s + 1)"
  , "  where"
  , "    Pn g l c = tokenPosn t"
  , "    s = tokenLength t"
  , emptyDoc
  , "-- | Get the number of characters in the token."
  , "tokenLength :: Token -> Int"
  , "tokenLength = length . prToken"
  , emptyDoc
  , "-- | Create a position symbol token."
  , "posToken :: TokSymbol -> Posn -> Token"
  , "posToken t p = PT p $ TK t"
  ]
  where

    layoutSymbols :: Doc ()
    layoutSymbols = vsep
      [ "indent', dedent', newline' :: TokSymbol"
        , "indent'  =" <+> printTokSymbol ("indent", indentId)
        , "dedent'  =" <+> printTokSymbol ("dedent", dedentId)
        , "newline' =" <+> printTokSymbol ("newline", newlineId)
      ]

    layoutDelimiters :: Doc ()
    layoutDelimiters = vsep
      [ "layoutDelimiters :: [OptDs]"
        , "layoutDelimiters = ["
        , indent 2 $
          vsep (punctuate comma $ printTuple <$> layoutKeywords) <+> rbracket
      ]
      where
        printTuple :: ((String, Int), Maybe (String, Int)) -> Doc ()
        printTuple (start, optStop) = vsep
          [ "OptDs" <+> parens ("Just" <+> parens (printTokSymbol start)) <+>
            case optStop of
              Nothing   -> "Nothing"
              Just stop -> "$ Just" <+> parens (printTokSymbol stop)
          ]

    escapeDelimiters :: Doc ()
    escapeDelimiters = vsep
      [ "escapeDelimiters :: [Ds] "
      , "escapeDelimiters = ["
      , indent 2 $
        vsep (punctuate comma $ printTuple <$> escLayoutKeywords) <+> rbracket
      ]
      where
        printTuple :: ((String, Int), (String, Int)) -> Doc ()
        printTuple (start, stop) = vsep
          [ "Ds" <+> parens (printTokSymbol start) <+> parens (printTokSymbol stop)]

    lineJoiners :: Doc ()
    lineJoiners = vsep
      [ "lineJoiners :: [TokSymbol]"
        , "lineJoiners = ["
        , indent 2 $
          vsep (punctuate comma $ printTokSymbol <$> layoutLineJoins)
          <+> rbracket
      ]

    printTokSymbol :: (String, Int) -> Doc ()
    printTokSymbol (tokName, tokId) = "TokSymbol" <+> viaShow tokName <+> fromString (show tokId)

    symbolsAndKeywords = _lbnfSymbolsKeywords lbnf

    indentId    = fromJust $ Map.lookup "indent" symbolsAndKeywords
    dedentId    = fromJust $ Map.lookup "dedent" symbolsAndKeywords
    newlineId   = fromJust $ Map.lookup "newline" symbolsAndKeywords

    layoutKeywords = (\(start, optStop) -> (withId start, withId <$> optStop)) <$> Map.toList (Map.map wpThing (_lbnfLayoutKeywords lbnf))
    escLayoutKeywords = (\(start, stop) -> (withId start, withId stop))        <$> Map.toList (Map.map wpThing (_lbnfLayoutEscKeywords lbnf))
    layoutLineJoins = withId <$> Map.keys (_lbnfLayoutLineJoins lbnf)

    withId keyword = let  symbol = theKeyword keyword
                          id = case Map.lookup symbol symbolsAndKeywords of
                            Just id0 -> id0
                            Nothing  -> error $ (show keyword) ++ " is not a terminal in the language and will be ignored"
                            in
                          (toList symbol, id)
