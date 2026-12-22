module Control.Concurrent.Async (mapConcurrently,mapConcurrently_) where
import Control.Concurrent
import Control.Exception
import Control.Monad (replicateM_)

-- Report failures independently of result order. In particular a blocked
-- early result must not hide a later worker's exception.
mapConcurrently :: (a -> IO b) -> [a] -> IO [b]
mapConcurrently f xs = do
  done <- newChan
  cells <- mapM (start done) xs
  replicateM_ (length cells) (waitOne done)
  mapM takeMVar cells
  where
    start done x = do
      cell <- newEmptyMVar
      _ <- forkIO (catch (do { y <- f x; putMVar cell y; writeChan done Nothing })
                         (\e -> writeChan done (Just (e :: SomeException))))
      return cell
    waitOne done = do
      result <- readChan done
      case result of
        Nothing -> return ()
        Just e -> throwIO (e :: SomeException)

mapConcurrently_ f xs = mapConcurrently f xs >> return ()
