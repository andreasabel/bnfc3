{-# LANGUAGE OverloadedStrings #-}
-- for type equality ~
{-# LANGUAGE TypeFamilies #-}

-- | The checker monad.
--
-- Responsible for throwing errors and accumulating warnings.
module BNFC.Check.Monad where

import BNFC.Abs qualified as A
import BNFC.CF
import BNFC.Interface.Backend (FeatureSupport, Features (..))
import BNFC.Prelude
import BNFC.Print (printTree)
import BNFC.Types.Position
import BNFC.Types.Regex (Regex)
import BNFC.Utils.List2 qualified as List2

-- * Specification

---------------------------------------------------------------------------

-- | Monad for error reporting and warnings.
class Monad m => MonadCheck m where
  fatalError :: FatalError -> m a
  recoverableError :: RecoverableError -> m ()
  warn :: Warning -> m ()

  -- | Set the file position for subsequent errors.
  atPosition :: ToPosition' p => p -> m a -> m a

  -- | Retrieve the stored position.
  askPosition :: m Position'

  -- lift MonadCheck through monad transformers

  default fatalError
    :: (MonadCheck n, MonadTrans t, t n ~ m)
    => FatalError
    -> m a
  fatalError = lift . fatalError

  default recoverableError
    :: (MonadCheck n, MonadTrans t, t n ~ m)
    => RecoverableError
    -> m ()
  recoverableError = lift . recoverableError

  default warn
    :: (MonadCheck n, MonadTrans t, t n ~ m)
    => Warning
    -> m ()
  warn = lift . warn

  default atPosition
    :: (MonadCheck n, MonadTransControl t, t n ~ m)
    => ToPosition' p
    => p
    -> m a
    -> m a
  atPosition = liftThrough . atPosition

  default askPosition
    :: (MonadCheck n, MonadTrans t, t n ~ m)
    => m Position'
  askPosition = lift askPosition

instance MonadCheck m => MonadCheck (ExceptT e m)

instance MonadCheck m => MonadCheck (ReaderT r m)

instance MonadCheck m => MonadCheck (StateT s m)

-- * Warnings and errors

---------------------------------------------------------------------------

-- | Fatal errors (check cannot continue).
data FatalError
  = --- Type checking expressions

    -- | Backend failed to initialize
    BackendInitFailed String
  | -- | The given label isn't contained in the 'Signature'.
    UndefinedLabel LabelName
  | -- | A list expression was found at the given type, which isn't a 'ListType'.
    ListsDontInhabitType Type
  | -- | A renaming was attempted but the new name collides with an already-existing name.
    -- First argument is the original place and name, second is the new name and the collision place
    RenamingCollides (WithPosition Text1) (WithPosition Text1)
  | -- | A name was rejected
    RejectedName (WithPosition Text1)
  deriving Show

-- | Any of these errors allows to continue BNFC, but may result in undesired/illformed output.
data RecoverableError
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
  | -- | Invalid type for label @(:[])@.
    InvalidLabelSg FunType
  | -- | Invalid type for label @_@.
    InvalidLabelWild FunType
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
  deriving Show

data Feature
  = -- | Backend supports colliding categories and labels/defines (if renamed)
    CollidingCatLabel
  | -- | Backend supports layout syntax
    LayoutSyntax
  | -- | Backend can create a makefile
    Makefile
  | -- | Backend supports @position@ tokens
    PositionTokens
  | -- | Backend supports @RMinus@ regexes
    RegexMinus
  deriving (Bounded, Enum, Show)

-- Will be displayed as "Backend does not support <pretty feature>"
instance Pretty Feature where
  pretty CollidingCatLabel = "collding category and labels/defines"
  pretty LayoutSyntax = "layout syntax"
  pretty Makefile = "creating makefiles"
  pretty PositionTokens = "positional tokens"
  pretty RegexMinus = "subtraction between regexes"

extractFeature :: forall b. Feature -> Features b -> FeatureSupport b
extractFeature CollidingCatLabel = featDuplicateNames
extractFeature LayoutSyntax = featLayoutSyntax
extractFeature Makefile = featMakefile
extractFeature PositionTokens = featPositionTokens
extractFeature RegexMinus = featRegexMinus

-- | Any of these warnings drops the useless or redundant definition.
data Warning
  = --- Error in some backends:

    -- | The label 'LabelName' clashes with a category of the same name defined at 'Position'.
    LabelClashesWithCategory LabelName Position
  | --- Coercions

    -- | @coercions _ 0@ does not add any rules.
    IgnoringNullCoercions
  | -- | A list rule with different coercion levels of the base category.
    --   Cannot implement faithful printer for such rules.
    NonUniformListRule Cat [Cat]
  | --- Type checking expressions

    -- | Grammar permits upper case parameters, but this isn't Haskell-style
    --   (which is the model for BNFC's expression syntax otherwise).
    ParameterShouldBeLowerCase VarName
  | -- | A parameter shadows a previous one.
    ShadowingParameter VarName
  | -- | The given label is shadowed by a parameter, which looks confusing.
    ShadowedByParameter VarName
  | --- Token definitions

    -- | Defined @token@ category may not match anything.
    EmptyToken CatName Regex
  | --- Comments

    -- | @comment ""@ is ignored.
    IgnoringEmptyLineComment
  | -- | @comment "" ""@ is ignored.
    IgnoringEmptyBlockComment
  | --- Layout

    -- | @layout [stop] ""@ is simply ignored
    EmptyLayoutKeyword
  | -- | @layout [stop] kw@ but @kw@ is not mentioned in the grammar.
    UndefinedLayoutKeyword Keyword
  | -- | This layout keyword already occurred in a pragma of the same kind.
    DuplicateLayoutKeyword Keyword Position
  | -- | @layout toplevel@ already appeared at 'Position'.
    DuplicateLayoutTop Position
  | -- | A category was renamed
    CategoryRename Text1 Text1
  | -- | A label was renamed
    LabelRename Text1 Text1
  | -- | A category was renamed
    DefineRename Text1 Text1
  deriving Show

-- * Types used only in the checker

---------------------------------------------------------------------------

-- | Intermediated form of categories.  (No builtins/token types recognized yet.)
type ICat = Cat' CatName

-- * Implementation

---------------------------------------------------------------------------

type PFatalError = WithPosition' FatalError

type PRecoverableError = WithPosition' RecoverableError

type PWarning = WithPosition' Warning

type PWarnErr = WithPosition' (Either RecoverableError Warning)

type RecoverableErrors = [PRecoverableError]

type Warnings = [PWarning]

type WarnErrs = [PWarnErr]

-- NB: We could choose a more efficient monoid, like difference lists.

-- | The LBNF checker monad.
newtype Check a = Check {unCheck :: ReaderT Position' (ExceptT PFatalError (Writer WarnErrs)) a}
  deriving (Applicative, Functor, Monad)

runCheck :: Check a -> (Warnings, RecoverableErrors, Either PFatalError a)
runCheck (Check m) = (ws, es, res)
 where
  (res, wes) = runWriter $ runExceptT $ m `runReaderT` Nothing
  (es, ws) = partitionEithers $ distributeF2 <$> wes

instance MonadCheck Check where
  fatalError :: FatalError -> Check a
  fatalError e = Check $ do
    p <- ask
    throwError $ WithPosition' p e

  recoverableError :: RecoverableError -> Check ()
  recoverableError e = Check $ do
    p <- ask
    tell [WithPosition' p $ Left e]

  warn :: Warning -> Check ()
  warn w = Check $ do
    p <- ask
    tell [WithPosition' p $ Right w]

  atPosition :: ToPosition' p => p -> Check a -> Check a
  atPosition p (Check m) = Check $ local (const $ toPosition' p) m

  askPosition :: Check Position'
  askPosition = Check ask

-- Pretty instances
---------------------------------------------------------------------------

instance Pretty FatalError where
  pretty =
    ("Fatal error:" <+>) . \case
      UndefinedLabel l ->
        "Undefined rule label" <+> quote l <> dot
      ListsDontInhabitType t ->
        "Cannot use list expressions at type" <+> quote t <> dot
      BackendInitFailed err ->
        "Initialization of backend failed:" <+> quote err <> dot
      RenamingCollides a b ->
        "Renaming according to rules made a collision:" <+> quote a <+> "and" <+> quote b <> dot
      RejectedName name ->
        "Name rejected by rules:" <+> (pretty name) <> dot

instance Pretty RecoverableError where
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
        "Empty-list label '[]' cannot be used for rule of type" <+> quote t <> dot
      InvalidLabelCons t ->
        "List label '(:)' cannot be used for rule of type" <+> quote t <> dot
      InvalidLabelSg t ->
        "Singleton-list label '(:[])' cannot be used for rule of type" <+> quote t <> dot
      InvalidLabelWild t ->
        "Coercion label '_' cannot be used for rule of type" <+> quote t <> dot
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
        "This backend does not support" <+> pretty feat <> ", but it is required for this grammar."

instance Pretty Warning where
  pretty =
    ("Warning:" <+>) . \case
      -- Renamings
      DefineRename from to ->
        "The backend renamed the definition" <+> quote from <+> "to" <+> quote to
      LabelRename from to ->
        "The backend renamed the label" <+> quote from <+> "to" <+> quote to
      CategoryRename from to ->
        "The backend renamed the category" <+> quote from <+> "to" <+> quote to
      --- Error in some backends:
      LabelClashesWithCategory l p ->
        "Label" <+> quote l <+> "clashes with category of the same name defined at" <+> pretty p <> dot
      --- Coercions
      IgnoringNullCoercions ->
        "'coercions ... 0' has no effect."
      NonUniformListRule c cs ->
        vsep
          [ "List rule uses different precedence levels"
              <+> parens (commaQuoteList cs)
              <+> "of the base category"
              <+> quote c
              <> dot
          , "Cannot implement a faithful printer for such rules."
          ]
      --- Type checking expressions
      ParameterShouldBeLowerCase x ->
        "Parameters like" <+> quote x <+> "should be lower case."
      ShadowingParameter x ->
        "Parameter" <+> quote x <+> "shadows a previous one."
      ShadowedByParameter x ->
        "The function in this application could be mistaken for parameter"
          <+> quote x
          <> "."
          <+> "Suggestion: rename the parameter."
      --- Token definitions
      EmptyToken c _r ->
        "Token" <+> quote c <+> "does not match any input."
      --- Comments
      IgnoringEmptyLineComment ->
        "Ignoring empty line comment definition."
      IgnoringEmptyBlockComment ->
        "Ignoring empty block comment definition."
      --- Layout
      EmptyLayoutKeyword ->
        "Ignoring empty layout keyword."
      UndefinedLayoutKeyword kw ->
        "Ignoring undefined layout keyword" <+> quote kw <> dot
      DuplicateLayoutKeyword kw p ->
        "Keyword" <+> quote kw <+> "is already defined as layout keyword at" <+> pretty p <> dot
      DuplicateLayoutTop p ->
        "Toplevel layout already declared at" <+> pretty p <> dot

-- -}
