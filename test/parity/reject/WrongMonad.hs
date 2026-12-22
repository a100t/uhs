module WrongMonad where
main = do
  x <- Just (1 :: Int)
  print x
