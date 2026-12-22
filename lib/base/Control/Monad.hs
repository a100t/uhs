module Control.Monad
  ( MonadPlus(..), ap, forM, forM_, liftA2, liftM, liftM2, liftM3
  , mapM, mapM_, sequence, sequence_, (>>=), (>>), (=<<), return, fail
  , when, unless, void, join, forever, replicateM, replicateM_, foldM, foldM_
  , zipWithM, zipWithM_, filterM, guard, (>=>), (<=<), (<$!>) ) where
import Prelude
import Uhs.PrimMonad

when :: Applicative m => Bool -> m () -> m ()
when test action = if test then action else pure ()
unless :: Applicative m => Bool -> m () -> m ()
unless test = when (not test)
guard :: MonadPlus m => Bool -> m ()
guard test = if test then return () else mzero
forever :: Monad m => m a -> m b
forever act = let loop = act >> loop in loop
void :: Functor f => f a -> f ()
void = fmap (const ())
forM_ :: Monad m => [a] -> (a -> m b) -> m ()
forM_ xs f = mapM_ f xs
replicateM :: Monad m => Int -> m a -> m [a]
replicateM n act = sequence (replicate n act)
replicateM_ :: Monad m => Int -> m a -> m ()
replicateM_ n act = sequence_ (replicate n act)
foldM :: Monad m => (a -> b -> m a) -> a -> [b] -> m a
foldM f z [] = return z
foldM f z (x:xs) = f z x >>= (\a -> foldM f a xs)
foldM_ :: Monad m => (a -> b -> m a) -> a -> [b] -> m ()
foldM_ f z xs = void (foldM f z xs)
join :: Monad m => m (m a) -> m a
join m = m >>= id
liftM :: Monad m => (a -> b) -> m a -> m b
liftM f a = a >>= (\x -> return (f x))
infixl 4 <$!>
(<$!>) :: Monad m => (a -> b) -> m a -> m b
f <$!> action = do
  x <- action
  let y = f x
  seq y (return y)
liftM2 :: Monad m => (a -> b -> c) -> m a -> m b -> m c
liftM2 f a b = do { x <- a; y <- b; return (f x y) }
liftM3 :: Monad m => (a -> b -> c -> d) -> m a -> m b -> m c -> m d
liftM3 f a b c = do { x <- a; y <- b; z <- c; return (f x y z) }
zipWithM :: Monad m => (a -> b -> m c) -> [a] -> [b] -> m [c]
zipWithM f xs ys = sequence (zipWith f xs ys)
zipWithM_ :: Monad m => (a -> b -> m c) -> [a] -> [b] -> m ()
zipWithM_ f xs ys = sequence_ (zipWith f xs ys)
filterM :: Monad m => (a -> m Bool) -> [a] -> m [a]
filterM p [] = return []
filterM p (x:xs) = do { keep <- p x; rest <- filterM p xs; return (if keep then x:rest else rest) }
infixr 1 >=>, <=<
(>=>) :: Monad m => (a -> m b) -> (b -> m c) -> a -> m c
f >=> g = \x -> f x >>= g
(<=<) :: Monad m => (b -> m c) -> (a -> m b) -> a -> m c
f <=< g = g >=> f
