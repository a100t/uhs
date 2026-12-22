module Control.Monad.Writer
  ( Writer, WriterT(..), runWriter, execWriter, execWriterT, mapWriterT
  , MonadWriter(..), module Control.Monad, module Control.Monad.Trans.Class ) where
import Control.Monad
import Control.Monad.Trans.Class
import Data.Functor.Identity
import Uhs.Writer

newtype WriterT w m a = WriterT { runWriterT :: m (a,w) }
type Writer w a = WriterT w Identity a
runWriter :: Writer w a -> (a,w)
runWriter p = runIdentity (runWriterT p)
execWriter p = snd (runWriter p)
execWriterT :: Functor m => WriterT w m a -> m w
execWriterT = fmap snd . runWriterT
mapWriterT f p = WriterT (f (runWriterT p))

instance Functor m => Functor (WriterT w m) where
  fmap f (WriterT a) = WriterT (fmap (\ ~(x,w) -> (f x,w)) a)
instance (Monoid w, Monad m) => Applicative (WriterT w m) where
  pure x = WriterT (return (x,mempty))
  (<*>) = ap
instance (Monoid w, Monad m) => Monad (WriterT w m) where
  WriterT p >>= k = WriterT (do
    ~(x,w) <- p
    ~(y,v) <- runWriterT (k x)
    return (y,mappend w v))
instance Monoid w => MonadTrans (WriterT w) where
  lift p = WriterT (p >>= (\x -> return (x,mempty)))

eff_writer :: Monad m => (a,w) -> WriterT w m a
eff_writer pair = WriterT (return pair)
eff_tell :: Monad m => w -> WriterT w m ()
eff_tell w = WriterT (return ((),w))
eff_listen :: Monad m => WriterT w m a -> WriterT w m (a,w)
eff_listen (WriterT p) = WriterT (p >>= (\pair -> return (pair,snd pair)))
eff_censor :: Monad m => (w -> w) -> WriterT w m a -> WriterT w m a
eff_censor f (WriterT p) = WriterT (p >>= (\ ~(x,w) -> return (x,f w)))
