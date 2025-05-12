module BNFC.Check.Messages.Warning (Warning (..), PWarning) where

import BNFC.CF
import BNFC.Prelude
import BNFC.Types.Position
import BNFC.Types.Regex (Regex)

-- | Warnings with optional position information
type PWarning = WithPosition' Warning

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
  | DeprecatedCons
  | DeprecatedSg
  | DeprecatedNil
  deriving Show

instance Pretty Warning where
  pretty =
    ("Warning:" <+>) . \case
      --- Error in some backends:
      LabelClashesWithCategory l p ->
        "The label"
          <+> quote l
          <+> "clashes with a category of the same name defined at"
          <+> pretty p
          <> dot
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
      DeprecatedCons -> "Haskell-style '(:)' is deprecated, use 'cons' instead."
      DeprecatedSg -> "Haskell-style '(:[])' is deprecated, use 'sing' instead."
      DeprecatedNil -> "Haskell-style '[]' is deprecated, use 'empty' instead."
