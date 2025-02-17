{-# LANGUAGE OverloadedStrings #-}
-- for type equality ~
{-# LANGUAGE TypeFamilies #-}

-- | The checker monad.
--
-- Responsible for throwing errors and accumulating warnings.
module BNFC.Check.Monad where

import BNFC.CF
import BNFC.Check.Messages
import BNFC.Prelude
import BNFC.Types.Position

-- * Specification

---------------------------------------------------------------------------

-- | Monad for error reporting and warnings.
class Monad m => MonadCheck m where
  instantError :: InstantError -> m a
  deferredError :: DeferredError -> m ()
  warn :: Warning -> m ()
  info :: Informative -> m ()

  -- | Set the file position for subsequent errors.
  atPosition :: ToPosition' p => p -> m a -> m a

  -- | Retrieve the stored position.
  askPosition :: m Position'

  -- lift MonadCheck through monad transformers

  default instantError
    :: (MonadCheck n, MonadTrans t, t n ~ m)
    => InstantError
    -> m a
  instantError = lift . instantError

  default deferredError
    :: (MonadCheck n, MonadTrans t, t n ~ m)
    => DeferredError
    -> m ()
  deferredError = lift . deferredError

  default warn
    :: (MonadCheck n, MonadTrans t, t n ~ m)
    => Warning
    -> m ()
  warn = lift . warn

  default info
    :: (MonadCheck n, MonadTrans t, t n ~ m)
    => Informative
    -> m ()
  info = lift . info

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

-- * Types used only in the checker

---------------------------------------------------------------------------

-- | Intermediated form of categories.  (No builtins/token types recognized yet.)
type ICat = Cat' CatName

-- * Implementation

---------------------------------------------------------------------------
-- NB: We could choose a more efficient monoid, like difference lists.

-- | The LBNF checker monad.
newtype Check a = Check {unCheck :: ReaderT Position' (ExceptT PInstantError (State CheckMessages)) a}
  deriving (Applicative, Functor, Monad)

runCheck :: Check a -> (CheckMessages, Either PInstantError a)
runCheck (Check m) = (msgs, res)
 where
  (res, msgs) = runState (runExceptT $ m `runReaderT` Nothing) mempty

instance MonadCheck Check where
  instantError :: InstantError -> Check a
  instantError e = Check $ do
    p <- ask
    throwError $ WithPosition' p e

  deferredError :: DeferredError -> Check ()
  deferredError e = Check $ do
    p <- ask
    modify . addErr $ WithPosition' p e

  warn :: Warning -> Check ()
  warn w = Check $ do
    p <- ask
    modify . addWarn $ WithPosition' p w

  info :: Informative -> Check ()
  info i = Check $ do
    p <- ask
    modify . addInfo $ WithPosition' p i

  atPosition :: ToPosition' p => p -> Check a -> Check a
  atPosition p (Check m) = Check $ local (const $ toPosition' p) m

  askPosition :: Check Position'
  askPosition = Check ask
