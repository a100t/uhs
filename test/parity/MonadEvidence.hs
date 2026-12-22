module MonadEvidence where
import Control.Monad (ap)
import Control.Monad.Trans.Class (MonadTrans(..))
import Control.Monad.Identity

newtype Wrap m a = Wrap { unwrap :: m a }

instance Functor m => Functor (Wrap m) where
  fmap f (Wrap act) = Wrap (fmap f act)

instance Monad m => Applicative (Wrap m) where
  pure x = Wrap (pure x)
  (<*>) = ap

instance Monad m => Monad (Wrap m) where
  Wrap action >>= k = Wrap (action >>= (unwrap . k))

instance MonadTrans Wrap where
  lift m = Wrap m

twice :: Monad m => (a -> m a) -> a -> m a
twice f a = do
  b <- f a
  f b

work :: Monad m => m Int -> Wrap m Int
work m = do
  x <- lift m
  twice (\v -> fmap (+1) (return v)) x

main = do
  print (runIdentity (unwrap (work (Identity 5))))
  print (maybe 0 id (unwrap (work (Just 6))))
  print (maybe 0 id (unwrap (work Nothing)))
  unwrap (work (return 40)) >>= print
  print (twice (\x -> [x,x+1]) (1::Int))
