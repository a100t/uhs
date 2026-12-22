module InferredActions where
import Control.Monad.Identity
import Control.Applicative ((<|>))

present p = (p >> return True) <|> return False

keepLeft a b = do
  x <- a
  b
  return x

main = do
  print (present [1,2::Int])
  print (maybe True id (present Nothing))
  print (runIdentity (keepLeft (Identity (7::Int)) (Identity False)))
  print (keepLeft [1,2::Int] [True,False])
  print (maybe 0 id (keepLeft (Just (4::Int)) Nothing))
  keepLeft (return (11::Int)) (putStrLn "done") >>= print
