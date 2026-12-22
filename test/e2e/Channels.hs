module Channels where
import Control.Concurrent
main = do
  q <- newChan
  cell <- newEmptyMVar
  forkIO (readChan q >>= putMVar cell)
  writeChan q 123
  writeChan q 456
  takeMVar cell >>= print
  readChan q >>= print
  putMVar cell 99
  forkIO (putMVar cell 100)
  takeMVar cell >>= print
  takeMVar cell >>= print
