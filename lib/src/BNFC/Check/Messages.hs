-- | Messages emitted by the LBNF Checker
module BNFC.Check.Messages
  ( module X
  , module BNFC.Check.Messages
  ) where

import BNFC.Check.Messages.DeferredError as X
import BNFC.Check.Messages.Informative as X
import BNFC.Check.Messages.InstantError as X
import BNFC.Check.Messages.Warning as X
import BNFC.Prelude

-- | Messages which results from the @Check@ phase of the BNFC pipeline
data CheckMessages = CheckMessages
  { checkWarnings :: [PWarning]
  -- ^ Warnings that should be highlighted to the user
  , checkDeferredErrors :: [PDeferredError]
  -- ^ Deferred errors are errors that should not let the compilation proceed,
  -- however they were deferred during checking such that the checking continued
  -- despite them
  , checkInformative :: [PInformative]
  -- ^ Informative pieces of information that are not erroneous in any way, but
  -- nevertheless should be highlighted
  }
  deriving Show

-- | Checks if the messages contains an error message that should terminate
-- the compilation pipeline
isErroneous :: CheckMessages -> Bool
isErroneous = null . checkDeferredErrors

-- | Adds a warning to some 'CheckMessages'
addWarn :: PWarning -> CheckMessages -> CheckMessages
addWarn w cm = cm {checkWarnings = w : (checkWarnings cm)}

-- | Adds a deferred error to some 'CheckMessages'
addErr :: PDeferredError -> CheckMessages -> CheckMessages
addErr w cm = cm {checkDeferredErrors = w : (checkDeferredErrors cm)}

-- | Adds an information message to some 'CheckMessages'
addInfo :: PInformative -> CheckMessages -> CheckMessages
addInfo w cm = cm {checkInformative = w : (checkInformative cm)}

instance Semigroup CheckMessages where
  (CheckMessages a1 b1 c1) <> (CheckMessages a2 b2 c2) =
    CheckMessages (a1 <> a2) (b1 <> b2) (c1 <> c2)

instance Monoid CheckMessages where
  mempty = CheckMessages [] [] []
  mappend = (<>)
  {-# INLINE mappend #-}
