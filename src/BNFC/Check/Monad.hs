-- | The checker monad.
--
-- Responsible for throwing errors and accumulating warnings.

{-# LANGUAGE NoImplicitPrelude #-}

module BNFC.Check.Monad where

import BNFC.Prelude

-- | The LBNF checker monad.

newtype Check a = Check { unCheck :: ReaderT Position' (ExceptT PFatalError (Writer WarnErrs)) a }
  deriving (Functor, Applicative, Monad)

runCheck :: Check a -> (Warnings, RecoverableErrors, Either PFatalError a)
runCheck (Check m) = (ws, es, res)
  where
  (res, wes) = runWriter $ runExceptT $ m `runReaderT` Nothing
  (es, ws)   = partitionEithers $ map distPositionEither wes

-- * Fatal errors (check cannot continue)

-- | Error messages of the LBNF checker

type PFatalError = WithPosition FatalError
data FatalError  = FatalError
  deriving Show

fatalError :: FatalError -> Check a
fatalError e = Check $ do
  p <- ask
  throwError $ WithPosition p e

-- * Warnings and recoverable errors

-- NB: We could choose a more efficient monoid, like difference lists.
type WarnErrs = [PWarnErr]
type PWarnErr = WithPosition (Either RecoverableError Warning)

type RecoverableErrors = [PRecoverableError]
type PRecoverableError = WithPosition RecoverableError
data RecoverableError
  = DelimitersNotSupported
      -- ^ The pragma 'delimiters' has been removed in BNFC 2.9.
  deriving Show

recoverableError :: RecoverableError -> Check ()
recoverableError e = Check $ do
  p <- ask
  tell [WithPosition p $ Left e]

type Warnings = [PWarning]
type PWarning = WithPosition Warning
data Warning = Warning
  deriving Show

warn :: Warning -> Check ()
warn w = Check $ do
  p <- ask
  tell [WithPosition p $ Right w]

-- * Positions

data WithPosition a = WithPosition
  { wpPos   :: Position'
  , wpThing :: a
  } deriving (Show, Functor, Foldable, Traversable)

type Position' = Maybe Position
data Position = Position
  { posLine :: Int  -- ^ Starting at line.
  , posCol  :: Int  -- ^ Starting at column.
  }
  deriving (Eq, Ord, Show)

-- | Set the file position for subsequent errors.
class AtPosition p where
  atPosition :: p -> Check a -> Check a

instance AtPosition Position' where
  atPosition p (Check m) = Check $ local (const p) m

instance AtPosition Position where
  atPosition = atPosition . Just

instance AtPosition (Int, Int) where
  atPosition = atPosition . uncurry Position

instance AtPosition (Maybe (Int,Int)) where
  atPosition = atPosition . fmap (uncurry Position)

-- * Tools

distPositionEither :: WithPosition (Either a b) -> Either (WithPosition a) (WithPosition b)
distPositionEither (WithPosition p e) = bimap (WithPosition p) (WithPosition p) e

-- -}
