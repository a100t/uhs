module IOErrors where

import System.IO.Error
import System.IO.Unsafe (unsafePerformIO)
import Control.Exception (finally)
import Data.IORef

{-# NOINLINE counter #-}
counter :: IORef Int
counter = unsafePerformIO (newIORef 0)

{-# NOINLINE tick #-}
tick :: Int
tick = unsafePerformIO (modifyIORef' counter (+1) >> readIORef counter)

main = do
  print (tick + tick)
  readIORef counter >>= print
  result <- catchIOError
    (finally (ioError (userError "inner") >> return 9) (modifyIORef' counter (+10)))
    (\e -> if isUserError e then return 7 else ioError e)
  print result
  readIORef counter >>= print
  catchIOError (catchIOError (ioError (userError "first"))
    (\e -> ioError (userError (ioeGetErrorString e ++ " again"))))
    (putStrLn . ioeGetErrorString)
  good <- catchIOError (return (userError "value")) (\_ -> error "unexpected failure")
  putStrLn (ioeGetErrorString good)
  _ <- catchIOError (return undefined) (\_ -> error "forced")
  catchIOError (catchIOError (return ()) (\_ -> error "stale catch") >> ioError (userError "outer"))
    (putStrLn . ioeGetErrorString)
  putStrLn (shows (23 :: Int) "!")
