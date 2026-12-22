module References where
import Data.IORef

main = do
  r <- newIORef (error "unused initial value")
  writeIORef r 9
  snapshot <- readIORef r
  modifyIORef r (\x -> x + 5)
  modifyIORef' r (\x -> x * 3)
  print snapshot
  readIORef r >>= print
  modifyIORef r (\_ -> error "unused lazy modification")
  writeIORef r 17
  readIORef r >>= print
