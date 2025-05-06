-- | Errors deferred by the LBNF checking, to facilitate further error collection
module BNFC.Check.Messages.DeferredError (DeferredError (..), PDeferredError, featureDesc) where

import BNFC.Abs qualified as A
import BNFC.CF
import BNFC.Interface
import BNFC.Prelude
import BNFC.Print (printTree)
import BNFC.Types.Position
import BNFC.Types.Regex (Regex)
import BNFC.Utils.List2 qualified as List2

type ICat = Cat' CatName

-- | Deferred error with optional position information
type PDeferredError = WithPosition' DeferredError

-- | Any of these errors allows to continue BNFC, but may result in undesired/illformed output.
data DeferredError
  = -- | The pragma @delimiters@ has been removed in BNFC 2.9.
    --   Pragma is ignored.
    DelimitersNotSupported
  | --- Pass 1 errors

    -- | E.g. trying to mix ordinary rules with list pragmas or @token@ definitions.
    --   Redefinition is ignored.
    IncompatibleDefinition ICat Position
  | -- | Trying to apply @coercions@ pragma to a 'CoerceCat', e.g. @coercions Exp3 2@.
    --   Pragma is ignored.
    -- Pass 2 errors
    CoercionsOfCoerceCat
  | -- | Trying to apply @coercions@ pragma to a 'BuiltinCat', e.g. @coercions Integer 2@.
    --   Pragma is ignored.
    CoercionsOfBuiltinCat
  | -- | Trying to apply @coercions@ pragma to a 'IdentCat', e.g. @coercions Ident 2@.
    --   Pragma is ignored.
    CoercionsOfIdentCat
  | -- | Trying to apply @coercions@ pragma to a 'TokenCat', e.g. @coercions Id 2@.
    --   Pragma is ignored.
    CoercionsOfTokenCat
  | --- Category resolution

    -- | This base category is not defined.
    UnknownCatName CatName
  | -- | Tried to make a precedence variant of a builtin category, like @Char3@.
    CoerceBuiltinCat BuiltinCat
  | -- | Tried to make a precedence variant of an ident category, like @Ident3@.
    CoerceIdentCat IdentCat
  | -- | Tried to make a precedence variant of a list category, like @[Arg3]@.
    CoerceListCat CatName
  | -- | Tried to make a precedence variant of a token category, like @Id3@.
    CoerceTokenCat CatName
  | --- Rule definition

    -- | The label 'LabelName' has been defined already, at 'Position'.
    DuplicateLabel LabelName Position
  | -- | The same BNF rule already exists, at 'Position'.
    DuplicateRHS Position
  | --- Type checking special labels

    -- | Cannot use ordinary or defined labels to construct a list category.
    InvalidListRule LabelName
  | -- | List label to construct non-list category.
    InvalidListLabel Type
  | -- | Invalid type for label @[]@.
    InvalidLabelNil FunType
  | -- | Invalid type for label @(:)@.
    InvalidLabelCons FunType
  | -- | Invalid type for label @(flip :)@.
    InvalidLabelSnoc FunType
  | -- | Invalid type for label @(:[])@.
    InvalidLabelSg FunType
  | -- | Invalid type for label @_@.
    InvalidLabelWild FunType
  | BothConsAndSnoc Cat
  | NonTerminatingList Cat
  | --- Type checking expressions

    -- | @define@ pragma with unused label is skipped, since we don't have its type.
    IgnoringUndeclaredFunction
  | -- | Type checker added missing parameters in a @define@.
    NotEnoughParameters (List1 String1)
  | -- | These parameters were ignored since they are too many, according to the type.
    DroppingSpuriousParameters (List1 A.Arg)
  | -- | A constructor/function misses arguments of the given types.
    MissingArguments LabelName (List1 Type)
  | -- | A constructor/function was given (these) more arguments than needed.
    DroppingSpuriousArguments LabelName (List1 A.Exp)
  | -- | An expression of the first type was expected, but it has the second type.
    ExpectedVsInferredType Type Type
  | --- Token definitions

    -- | Defined @token@ category matches the empty string.
    -- Such a token can be produced by the lexer when nothing else can be produced,
    -- but then it can be produced infinitely often without making progress.
    -- This may result in a loop in the lexer.
    -- Token definition is kept.
    NullableToken CatName Regex
  | --- Comments

    -- | One of the delimiters of a block comment is empty.
    IllformedBlockComment
  | --- Layout

    -- | A keyword appears both in @layout@ and @layout stop@.
    --   The redefinition is ignored.
    -- Final checks
    ConflictingUsesOfLayoutKeyword Keyword Position
  | -- | No entrypoints have been defined.
    --   This is an error that does not block any other checks,
    --   so it is "recoverable".
    --   But it flags failure of the check phase,
    --   because later phases (e.g. parser generation) will crash.
    EmptyGrammar
  | -- | A feature is used in the LBNF file that the given backend
    -- reports not supporting
    FeatureNotSupported Feature
  | -- | A name was rejected
    RejectedName Text1
  | -- | A renaming was attempted but the new name collides with an already-existing name.
    -- This error's location is the item that is about to be renamed. First argument is
    -- the item that is about to be renamed. Second argument is what it collides with.
    RenamingCollides Text1 (WithPosition' Text1)
  deriving Show

-- Will be displayed as "Backend does not support <pretty feature>"
featureDesc :: Feature -> Text
featureDesc DuplicateNames = "collding category and labels/defines"
featureDesc LayoutSyntax = "layout syntax"
featureDesc Makefile = "creating makefiles"
featureDesc PositionTokens = "positional tokens"
featureDesc RegexMinus = "subtraction between regexes"

instance Pretty DeferredError where
  pretty =
    ("Error:" <+>) . \case
      --- Parse errors
      DelimitersNotSupported ->
        "Ignoring pragma 'delimiters'. It has been removed in BNFC 2.9."
      --- Pass 1 errors
      IncompatibleDefinition _c p ->
        "Definition is incompatible with previous one at" <+> pretty p <> dot
      CoercionsOfCoerceCat ->
        "Ignoring 'coercions' pragma: category already has a precedence level."
      -- Pass 2 errors
      CoercionsOfBuiltinCat ->
        "Ignoring 'coercions' pragma applied to builtin category."
      CoercionsOfIdentCat ->
        "Ignoring 'coercions' pragma applied to builtin category 'Ident'."
      CoercionsOfTokenCat ->
        "Ignoring 'coercions' pragma applied to token category."
      --- Category resolution
      UnknownCatName c ->
        "Undefined category" <+> quote c <> dot
      CoerceBuiltinCat b ->
        "Builtin categories" <+> parens ("like" <+> quote b) <+> "cannot have a precedence level."
      CoerceIdentCat i ->
        "Identifier category" <+> quote i <+> "cannot have a precedence level."
      CoerceListCat c ->
        "List categories" <+> parens ("like for" <+> quote c) <+> "cannot have a precedence level."
      CoerceTokenCat c ->
        "Token categories" <+> parens ("like" <+> quote c) <+> "cannot have a precedence level."
      --- Rule definition
      DuplicateLabel l p ->
        "Rule label" <+> quote l <+> "has already been defined at" <+> pretty p <> dot
      DuplicateRHS p ->
        "This rule has already been given at" <+> pretty p <> dot
      --- Type checking special labels
      InvalidListRule l ->
        "Ordinary labels like" <+> quote l <+> "cannot be used for list categories."
      InvalidListLabel c ->
        "A list label cannot be used for ordinary categories like" <+> quote c <> dot
      InvalidLabelNil t ->
        "Empty-list label 'empty' cannot be used for rule of type" <+> quote t <> dot
      InvalidLabelCons t ->
        "List label 'cons' cannot be used for rule of type" <+> quote t <> dot
      InvalidLabelSnoc t ->
        "List label 'snoc' cannot be used for rule of type" <+> quote t <> dot
      InvalidLabelSg t ->
        "Singleton-list label 'sing' cannot be used for rule of type" <+> quote t <> dot
      InvalidLabelWild t ->
        "Coercion label '_' cannot be used for rule of type" <+> quote t <> dot
      BothConsAndSnoc t ->
        "List category" <+> quote t <+> "has both cons and snoc constructors."
      NonTerminatingList t ->
        "List category" <+> quote t <+> "has no 'empty' or 'sing' rule, and cannot terminate."
      --- Type checking expressions
      IgnoringUndeclaredFunction ->
        "Ignoring 'define' pragma for unknown label."
      NotEnoughParameters _xs ->
        "This 'define' needs more parameters."
      DroppingSpuriousParameters xs ->
        vsep
          [ "This 'define' has too many parameters."
          , "Dropping" <+> commaQuoteList' (fmap (fromString . printTree) xs) <> dot
          ]
      MissingArguments l _ts ->
        "Not enough arguments given to" <+> quote l <> dot
      DroppingSpuriousArguments l es ->
        vsep
          [ "Function" <+> pretty l <+> "has too many arguments."
          , "Dropping the last"
              <+> List2.caseList1 es (const "argument.") (\n -> pretty (length n) <+> "arguments.")
          ]
      ExpectedVsInferredType t1 t2 ->
        "Mismatch between inferred type" <+> quote t1 <+> "and expected type" <+> quote t2 <> dot
      --- Token definitions
      NullableToken c _r ->
        "Token" <+> quote c <+> "matches the empty string, which might make the lexer loop."
      --- Comments
      IllformedBlockComment ->
        "Ignoring illformed 'comment' pragma.  Both block comment delimiters must be non-empty."
      --- Layout
      ConflictingUsesOfLayoutKeyword kw p ->
        "Ignoring this layout pragma for"
          <+> quote kw
          <+> "as it conflicts with the one at"
          <+> pretty p
          <> dot
      -- Final checks
      EmptyGrammar ->
        "This grammar has no entry points."
      FeatureNotSupported feat ->
        "This backend does not support"
          <+> pretty (featureDesc feat)
          <> ", but it is required for this grammar."
      RejectedName name ->
        "The name" <+> quote name <+> "was rejected by a rule" <> dot
      RenamingCollides a b ->
        "Renaming according to rules made a collision:" <+> quote a <+> "and" <+> quote b <> dot
