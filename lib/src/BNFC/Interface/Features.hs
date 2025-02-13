module BNFC.Interface.Features where

import BNFC.Interface.Backend (Backend, BackendExec, FeatureSupport (..), Features (..))
import BNFC.Prelude

-- | Feature flag indicating that a backend supports conflicting label and
-- category names
supportsDuplicateNames :: Features backend
supportsDuplicateNames = mempty {featDuplicateNames = Supported}

-- | Feature flag indicating that a backend may support conflicting label and
-- category names, depending on the global and backend-specific options. Takes
-- a string which is the reason for the partial support/when it is and is not
-- supported
duplicateNamesIf :: BackendExec backend Bool -> Text -> Features backend
duplicateNamesIf c d = mempty {featDuplicateNames = Dependent c d}

supportsLayoutSyntax :: Features backend
supportsLayoutSyntax = mempty {featLayoutSyntax = Supported}

layoutSyntaxIf :: BackendExec backend Bool -> Text -> Features backend
layoutSyntaxIf c d = mempty {featLayoutSyntax = Dependent c d}

supportsPositionTokens :: Features backend
supportsPositionTokens = mempty {featPositionTokens = Supported}

positionTokensIf :: BackendExec backend Bool -> Text -> Features backend
positionTokensIf c d = mempty {featPositionTokens = Dependent c d}

supportsMakefile :: Features backend
supportsMakefile = mempty {featMakefile = Supported}

makefileIf :: BackendExec backend Bool -> Text -> Features backend
makefileIf c d = mempty {featMakefile = Dependent c d}

supportsRegexMinus :: Features backend
supportsRegexMinus = mempty {featRegexMinus = Supported}

regexMinusIf :: BackendExec backend Bool -> Text -> Features backend
regexMinusIf c d = mempty {featRegexMinus = Dependent c d}
