{-# LANGUAGE QuasiQuotes #-}

module BNFC.Backend.Rust.Lexer where

import BNFC.CF
import BNFC.Interface.Backend
import BNFC.Interface.GlobalOptions
import BNFC.Prelude
import BNFC.Types.Regex
import Data.List qualified as List
import Data.Map qualified as Map
import Data.String.Interpolate (i)

import BNFC.Backend.Rust.Utilities.Constraint
import BNFC.Backend.Rust.Utilities.Text

rustLexer
  :: RustConstraint b
  => BackendExec b Result
rustLexer = do
  globalOpts <- asks envGlobalOpts
  lbnf <- asks envLbnf
  rustToken <- generateRustToken
  let cfName = takeBaseName . optInput $ globalOpts
  let lexerSpecification =
        [i|
  |]
  return [(addExtension "lexer" "rs", lexerSpecification)]

generateRustToken :: RustConstraint b => BackendExec b Text
generateRustToken = do
  skip <- generateSkip
  let tokens = undefined
  -- let output =
  --       [i|
  --   \#[derive(Logos, Debug)]
  --   \#[logos(skip #{skip})]
  --   pub enum Token {
  --     #{tokens}
  --   }
  -- \|]
  let output = undefined
  return output

generateSkip :: RustConstraint b => BackendExec b RawRustString
generateSkip = do
  lbnf <- asks envLbnf
  let multilineCommentRegex = mkRegMultilineComment
  return undefined

-- unicode letters only
generateKeywords :: LBNF -> [Text]
generateKeywords _ = undefined

-- non-letters
generateSymbols :: RustConstraint b => BackendExec b [Text]
generateSymbols = undefined

generateTokens :: LBNF -> [Text]
generateTokens _ = undefined

generateCallbacksMod :: RustConstraint b => BackendExec b Text
generateCallbacksMod = do
  lbnf <- asks envLbnf
  let fns = generateBuiltins lbnf
  return
    $ if null fns
      then ""
      else
        mconcat $ List.intersperse ("\n\n" :: Text) (prelude : (fns <> [postlude]))
 where
  prelude :: Text
  prelude =
    [i|
      mod builtins {
        use super::Token;
        use logos::Lexer;
    |]
  postlude :: Text
  postlude = "}"

generateBuiltins :: LBNF -> [Text]
generateBuiltins lbnf = catMaybes usedCbs
 where
  builtins :: [BuiltinCat]
  builtins = Map.keys (_lbnfParserBuiltins lbnf)

  ifBuiltin :: BuiltinCat -> Text -> Maybe Text
  ifBuiltin cat text = if cat `elem` builtins then Just text else Nothing

  usedCbs :: [Maybe Text]
  usedCbs =
    [ if null (_lbnfTokenDefs lbnf) then Nothing else Just customCb
    , ifBuiltin BChar charCb
    , ifBuiltin BDouble doubCb
    , ifBuiltin BInteger intCb
    , ifBuiltin BString stringCb
    , if BChar `elem` builtins || BString `elem` builtins then Just handleEscape else Nothing
    ]

  customCb :: Text
  customCb =
    [i|
    pub(super) fn custom_cb(lex: &mut Lexer<Token>) -> String {
        lex.slice().to_owned()
    }
  |]

  charCb :: Text
  charCb =
    [i|
    pub(super) fn char_cb(lex: &mut Lexer<Token>) -> char {
        let slice = &lex.slice()[1..];
        let fst = slice.chars().nth(0).unwrap();
        if fst == '\\' {
            handle_escape(slice.chars().nth(1).unwrap())
        } else {
            fst
        }
    }
  |]

  stringCb :: Text
  stringCb =
    [i|
    pub(super) fn str_cb(lex: &mut Lexer<Token>) -> String {
        let slice = lex.slice();
        let slice = &slice[1..slice.len() - 1];
        slice.chars().filter_map(escape_handler()).collect()
    }

    fn escape_handler() -> impl FnMut(char) -> Option<char> {
        let mut last_escape = false;
        move |c| {
            if last_escape {
                last_escape = false;
                return Some(handle_escape(c));
            } else if c == '\\' {
                last_escape = true;
                return None;
            } else {
                return Some(c);
            }
        }
    }
  |]

  intCb :: Text
  intCb =
    [i|
    pub(super) fn integer_cb(lex: &mut Lexer<Token>) -> usize {
        lex.slice().parse().unwrap()
    }
  |]

  doubCb :: Text
  doubCb =
    [i|
    pub(super) fn double_cb(lex: &mut Lexer<Token>) -> f64 {
        lex.slice().parse().unwrap()
    }
  |]

  handleEscape :: Text
  handleEscape =
    [i|
    fn handle_escape(c: char) -> char {
        match c {
            'r' => '\\r',
            'n' => '\\n',
            't' => '\\t',
            'f' => '\\u{C}',
            '\\' => '\\\\',
            '\\'' => '\\'',
            '\\"' => '\\"',
            c => panic!("Unknown escape {c}"),
        }
    }
  |]
