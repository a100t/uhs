module Control.Monad.Reader
  ( Reader, ReaderT(..), runReader, withReaderT, withReader, mapReaderT
  , MonadReader(..), module Control.Monad, module Control.Monad.Trans.Class ) where
import Control.Monad
import Control.Monad.Trans.Class
import Data.Functor.Identity
import Uhs.Reader

newtype ReaderT r m a = ReaderT { runReaderT :: r -> m a }
type Reader r a = ReaderT r Identity a
runReader :: Reader r a -> r -> a
runReader p r = runIdentity (runReaderT p r)
withReaderT f p = ReaderT (\r -> runReaderT p (f r))
withReader :: (r -> r') -> Reader r' a -> Reader r a
withReader = withReaderT
mapReaderT f p = ReaderT (\r -> f (runReaderT p r))

instance Functor m => Functor (ReaderT r m) where
  fmap f p = ReaderT (\r -> fmap f (runReaderT p r))
instance Applicative m => Applicative (ReaderT r m) where
  pure x = ReaderT (\_ -> pure x)
  f <*> x = ReaderT (\r -> runReaderT f r <*> runReaderT x r)
instance Monad m => Monad (ReaderT r m) where
  p >>= k = ReaderT (\r -> runReaderT p r >>= (\x -> runReaderT (k x) r))
instance MonadFail m => MonadFail (ReaderT r m) where
  fail msg = ReaderT (\_ -> fail msg)
instance MonadTrans (ReaderT r) where
  lift p = ReaderT (\_ -> p)

eff_ask :: Monad m => ReaderT r m r
eff_ask = ReaderT return
eff_asks :: Monad m => (r -> a) -> ReaderT r m a
eff_asks f = ReaderT (\r -> return (f r))
eff_reader :: Monad m => (r -> a) -> ReaderT r m a
eff_reader = eff_asks
eff_local :: (r -> r) -> ReaderT r m a -> ReaderT r m a
eff_local = withReaderT
eff_mapReaderT = mapReaderT
