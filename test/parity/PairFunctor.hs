module PairFunctor where
import Data.List (sortOn)
import Data.Ord (Down(..))
import Control.Monad.Reader
import Control.Monad.Writer
import Data.Functor.Identity
import qualified Data.Set as S
import qualified Data.Map as M

second :: Functor f => f (Int,Char) -> f Char
second = fmap snd

work :: ReaderT Int (WriterT ([Int],String) Identity) Int
work = do
  i <- ask
  tell ([i],"trace")
  return (i+1)

main = do
  print (reverse <$> concat <$> Just [[1,2],[3::Int]])
  print (((+) <$> (*2) <*> (+1)) (3::Int))
  print (((+1) >>= (\n x -> n*x)) (4::Int))
  print (second ("keep",(1,'b')))
  print (fmap (fmap snd) ("x",(True,(4::Int,'q'))))
  print (runIdentity (fmap (fmap snd) (runWriterT (runReaderT work 6))))
  print (traverse (\x -> if x == 2 then Nothing else Just x) [1,2,undefined::Int])
  let allM f xs = and <$> traverse f xs
  print (allM Just [True,False])
  print (allM (\x -> [x,not x]) [True,False])
  print (sequenceA [[1,2],[3,4]] :: [[Int]])
  print (snd (fmap not (undefined,False)))
  print (fst (fmap (error "lazy") (True,undefined)))
  print (sortOn (Down . fst) [(3::Int,'a'),(4,'b'),(3,'c')])
  let a = M.singleton 'x' (1::Int)
      b = M.fromList [('y',2),('x',3)]
  print (M.toList (mconcat [a,mempty,b]))
  print (S.toList (S.singleton 'a' <> S.singleton 'b'))
