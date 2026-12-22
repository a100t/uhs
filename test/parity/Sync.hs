module Sync where
import Control.Concurrent
import Control.Concurrent.QSem
import Control.Monad
import Data.IORef
import GHC.IORef (atomicSwapIORef)

main = do
  cell <- newEmptyMVar
  tryPutMVar cell (41 :: Int) >>= print
  tryPutMVar cell undefined >>= print
  readMVar cell >>= print
  takeMVar cell >>= print
  gate <- newQSem 0
  total <- newIORef (0 :: Int)
  done <- newChan
  forM_ [1..16] (\i -> forkIO (do
    waitQSem gate
    atomicModifyIORef' total (\n -> (n+i,()))
    writeChan done ()))
  replicateM_ 16 (signalQSem gate)
  replicateM_ 16 (readChan done)
  atomicSwapIORef total 0 >>= print
  readIORef total >>= print
  print (maybe 0 id (foldM (\n x -> liftM (+x) (Just n)) (0 :: Int) [1..6]))
