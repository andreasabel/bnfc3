module BNFC.Interface.Features
  ( supportsDuplicateNames
  , duplicateNames
  , supportsLayoutSyntax
  , layoutSyntaxIf
  )
where

import BNFC.Interface.Backend (Backend, BackendExec, FeatureSupport (..), Features (..))
import BNFC.Prelude

instance Semigroup (FeatureSupport backend) where
  (<>) Supported _ = Supported
  (<>) _ Supported = Supported
  (<>) d@(Dependent _ _) _ = d
  (<>) _ d@(Dependent _ _) = d
  (<>) Unsupported Unsupported = Unsupported

instance Monoid (FeatureSupport backend) where
  mempty = Unsupported

instance Semigroup (Features backend) where
  (<>) (Features a1 b1) (Features a2 b2) = Features (a1 <> a2) (b1 <> b2)

instance Monoid (Features backend) where
  mempty = Features mempty mempty

-- | Feature flag indicating that a backend supports conflicting label and
-- category names
supportsDuplicateNames :: Features backend
supportsDuplicateNames = mempty {duplicateNames = Supported}

-- | Feature flag indicating that a backend may support conflicting label and
-- category names, depending on the global and backend-specific options. Takes
-- a string which is the reason for the partial support/when it is and is not
-- supported
duplicateNamesIf :: BackendExec backend Bool -> String -> Features backend
duplicateNamesIf c d = mempty {duplicateNames = Dependent c d}

-- duplicateNamesIf (backendOptions <&> checkFoo) "Only available with --foo flag"

supportsLayoutSyntax :: Features backend
supportsLayoutSyntax = mempty {layoutSyntax = Supported}

layoutSyntaxIf :: BackendExec backend Bool -> String -> Features backend
layoutSyntaxIf c d = mempty {layoutSyntax = Dependent c d}
