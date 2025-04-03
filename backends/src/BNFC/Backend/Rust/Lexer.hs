{-# LANGUAGE QuasiQuotes #-}

module BNFC.Backend.Rust.Lexer where

import BNFC.CF
import BNFC.Interface
import BNFC.Prelude
import BNFC.Types.Position
import BNFC.Types.Regex
import Control.Monad.Writer (execWriter)
import Data.List qualified as List
import Data.Map qualified as Map
import Data.String.Interpolate (i, __i)
import Data.Text qualified as Text

import BNFC.Backend.Rust.Options
import BNFC.Backend.Rust.State
import BNFC.Backend.Rust.Utilities.Constraint
import BNFC.Backend.Rust.Utilities.Mod
import BNFC.Backend.Rust.Utilities.Path
import BNFC.Backend.Rust.Utilities.StaticFiles
import BNFC.Backend.Rust.Utilities.StdLib
import BNFC.Backend.Rust.Utilities.Text

-- | Indent
sp :: Text
sp = "    "

rustLexer
  :: RustConstraint b
  => BackendExec b FileOutputs
rustLexer = do
  modReg ModLexer
  rustToken <- generateRustToken
  rustMod <- generateCallbacksMod
  path <- pathMod ModLexer
  pos <- posDecl
  genBy <- modGenBy ModLexer
  let lexerSpecification =
        [__i|
        #{genBy}

        use logos::Logos;
        use std::num::{ParseFloatError, ParseIntError};
        #{pos}

        #{errorTy}

        #{rustToken}

        #{rustMod}
  |]

  return
    [ FileContents
        path
        lexerSpecification
    ]

errorTy :: Text
errorTy =
  [i|
\#[derive(Default, Debug, Clone, PartialEq, Eq, thiserror::Error)]
pub enum Error {
    \#[error("Failed to lex token")]
    \#[default]
    Lexer,
    \#[error("Failed to parse integer: {0}")]
    ParseInt(\#[from] ParseIntError),
    \#[error("Failed to parse double: {0}")]
    ParseDouble(\#[from] ParseFloatError),
}
|]

posDecl :: RustConstraint b => BackendExec b Text
posDecl = do
  usePos <- asks envLbnf <&> hasPositionToken
  return
    $ if usePos
      then
        ([i|pub type Position = #{posType};|] :: Text)
      else ""

generateRustToken :: RustConstraint b => BackendExec b Text
generateRustToken = do
  skip <- generateSkip
  allStuff <-
    sequence
      $ [{-generateKeywords, generateSymbols-} genKeywordsSymbols, generateTokens, generateBuiltinTokens]
  let tokens = Text.intercalate "\n" (concat allStuff)
  let output =
        [__i|
        \#[derive(Logos, Debug, Clone)]
        \#[logos(error = Error)]
        \#[logos(skip #{skip})]
        pub enum Token {
        #{tokens}
        }
        |]
  return output

generateSkip :: RustConstraint b => BackendExec b RawRustString
generateSkip = do
  lbnf <- asks envLbnf
  let blockComments = map (\(BlockComment a b) -> (toList a, toList b)) (Map.elems (_lbnfBlockComments lbnf))
  let blockCommentRegex = rAlts (map (uncurry mkRegMultilineComment) blockComments)
  let lineComments = map (\(LineComment c) -> toList c) (Map.elems (_lbnfLineComments lbnf))
  let lineCommentRegex = rAlts (map mkRegComment lineComments)
  -- Smart constructor joins char classes
  let whitespace = rAlts [rChar ' ', rChar '\t', rChar '\n']
  return . regexToRawRustString $ rAlts [blockCommentRegex, lineCommentRegex, whitespace]

genKeywordsSymbols :: RustConstraint b => BackendExec b [Text]
genKeywordsSymbols = do
  idMap <- gets rustSymKws
  lbnf <- asks envLbnf
  let symKws = Map.keys (_lbnfSymbolsKeywords lbnf)
  result <- forM symKws $ \s1 -> do
    let name = case Map.lookup s1 idMap of
          Just t -> t
          Nothing -> error $ "Symbol/keyword not defined: " ++ show s1
    return
      [__i|
        #{sp}\#[token(#{textToRawRustString . toText . fromString1 $ s1})]
        #{sp}#{name},
        |]
  return result

{-
-- unicode letters only
generateKeywords :: RustConstraint b => BackendExec b [Text]
generateKeywords = do
  lbnf <- asks envLbnf
  let keywords = Map.keys (_lbnfKeywords lbnf)
  let mapper = \kw ->
        [__i|
        #{sp}\#[token(#{textToRawRustString . toText . fromString1 . theKeyword $ kw})]
        #{sp}K#{toList . theKeyword $ kw},
            |]
  return $ map mapper keywords

-- non-letters
generateSymbols :: forall b. RustConstraint b => BackendExec b [Text]
generateSymbols = do
  lbnf <- asks envLbnf
  let symbols = Map.keys (_lbnfSymbols lbnf)
  result <- forM symbols $ \sym -> do
    name <- symbolName sym
    return
      [__i|
        #{sp}\#[token(#{textToRawRustString . toText . fromString1 . theSymbol $ sym})]
        #{sp}#{name},
        |]
  return result
 where
  symbolName :: Symbol -> BackendExec b Text1
  symbolName sym = do
    defSymbols <- gets rustSymbols
    case Map.lookup sym defSymbols of
      Just t -> return t
      Nothing -> do
        let text = text1 'S' (show (Map.size defSymbols))
        modify (\s -> s {rustSymbols = Map.insert sym text (rustSymbols s)})
        return text
-}

generateTokens :: RustConstraint b => BackendExec b [Text]
generateTokens = do
  lbnf <- asks envLbnf
  -- tokens :: [(CatName, TokenDef, isPositional? :: Bool)]
  let tokens = map (\(a, b) -> (a, wpThing b, isPosToken (wpThing b))) (Map.toList (_lbnfTokenDefs lbnf))
  let mapper = \(cat, tok, pos) ->
        if pos
          then
            [__i|
              #{sp}\#[regex(#{regexToRawRustString . regexToken $ tok}, callbacks::custom_cb_pos)]
              #{sp}T#{toList cat}((::std::string::String, Position)),
                  |]
          else
            [__i|
              #{sp}\#[regex(#{regexToRawRustString . regexToken $ tok}, callbacks::custom_cb)]
              #{sp}T#{toList cat}(::std::string::String),
                  |]
  return $ map mapper tokens

generateBuiltinTokens :: RustConstraint b => BackendExec b [Text]
generateBuiltinTokens = do
  lbnf <- asks envLbnf
  let builtins = Map.keys (_lbnfParserBuiltins lbnf)
  opts <- asks envBackendOpts
  return . execWriter $ do
    if BDouble `elem` builtins
      then
        tell
          $ [__i|
            #{sp}\#[regex(r"\\d+\\.\\d+(e-?\\d+)?", callbacks::double_cb)]
            #{sp}Double(#{show (floatRepr opts)}),
        |]
          : []
      else pure ()
    if BInteger `elem` builtins
      then
        tell
          $ [__i|
            #{sp}\#[regex(r"\\d+", callbacks::integer_cb)]
            #{sp}Integer(#{show (intRepr opts)}),
        |]
          : []
      else pure ()
    if BChar `elem` builtins
      then
        tell
          $ [__i|
            #{sp}\#[regex(r"'([^'\\\\]|\\\\[\\\\'tnrf])'", callbacks::char_cb)]
            #{sp}Char(char),
        |]
          : []
      else pure ()
    if BString `elem` builtins
      then
        tell
          $ [__i|
            #{sp}\#[regex(r\#""([^\\\\"]|\\\\[\\\\"tnrf])*""\#, callbacks::str_cb)]
            #{sp}String(#{strType}),
        |]
          : []
      else pure ()

generateCallbacksMod :: RustConstraint b => BackendExec b Text
generateCallbacksMod = do
  lbnf <- asks envLbnf
  opts <- asks envBackendOpts
  let fns = generateBuiltins (intRepr opts) (floatRepr opts) lbnf
  let super :: Text = if (hasPositionToken lbnf) then "{Token, Position}" else "Token"
  let body = mconcat $ List.intersperse ("\n    " :: Text) fns
  return
    $ if null fns
      then ""
      else
        [__i|
      mod callbacks {
          use super::#{super};
          \#[allow(unused_imports)]
          use std::num::{ParseFloatError, ParseIntError};
          use logos::Lexer;

          #{body}
      }
    |]

generateBuiltins :: IntRepr -> FloatRepr -> LBNF -> [Text]
generateBuiltins intRepr floatRepr lbnf = concat . map (Text.split (== '\n')) $ (catMaybes usedCbs)
 where
  builtins :: [BuiltinCat]
  builtins = Map.keys (_lbnfParserBuiltins lbnf)

  ifBuiltin :: BuiltinCat -> Text -> Maybe Text
  ifBuiltin cat = toMaybe (cat `elem` builtins)

  usedCbs :: [Maybe Text]
  usedCbs =
    [ toMaybe (hasNoPositionToken lbnf) customCb
    , toMaybe (hasPositionToken lbnf) customCbPos
    , ifBuiltin BChar charCb
    , ifBuiltin BDouble doubCb
    , ifBuiltin BInteger intCb
    , ifBuiltin BString stringCb
    , if BChar `elem` builtins || BString `elem` builtins then Just handleEscape else Nothing
    ]

  customCb :: Text
  customCb =
    [__i|
    pub(super) fn custom_cb(lex: &mut Lexer<Token>) -> #{strType} {
        lex.slice().to_owned()
    }
  |]

  customCbPos :: Text
  customCbPos =
    [__i|
    pub(super) fn custom_cb_pos(lex: &mut Lexer<Token>) -> (#{strType}, Position) {
        (lex.slice().to_owned(), lex.span())
    }
  |]

  charCb :: Text
  charCb =
    [__i|
    pub(super) fn char_cb(lex: &mut Lexer<Token>) -> char {
        let slice = &lex.slice()[1..];
        let fst = slice.chars().next().unwrap();
        if fst == '\\\\' {
            handle_escape(slice.chars().nth(1).unwrap())
        } else {
            fst
        }
    }
  |]

  stringCb :: Text
  stringCb =
    [__i|
    pub(super) fn str_cb(lex: &mut Lexer<Token>) -> #{strType} {
        let slice = lex.slice();
        let slice = &slice[1..slice.len() - 1];
        slice.chars().filter_map(escape_handler()).collect()
    }

    fn escape_handler() -> impl FnMut(char) -> Option<char> {
        let mut last_escape = false;
        move |c| {
            if last_escape {
                last_escape = false;
                Some(handle_escape(c))
            } else if c == '\\\\' {
                last_escape = true;
                None
            } else {
                Some(c)
            }
        }
    }
  |]

  intCb :: Text
  intCb =
    [__i|
    pub(super) fn integer_cb(lex: &mut Lexer<Token>) -> Result<#{show intRepr}, ParseIntError> {
        lex.slice().parse()
    }
  |]

  doubCb :: Text
  doubCb =
    [__i|
    pub(super) fn double_cb(lex: &mut Lexer<Token>) -> Result<#{show floatRepr}, ParseFloatError> {
        lex.slice().parse()
    }
  |]

  handleEscape :: Text
  handleEscape =
    [__i|
    fn handle_escape(c: char) -> char {
        match c {
            'r' => '\\r',
            'n' => '\\n',
            't' => '\\t',
            'f' => '\\u{C}',
            '\\\\' => '\\\\',
            '\\'' => '\\'',
            '\\"' => '\\"',
            c => panic!("Unknown escape {c}"),
        }
    }
  |]
