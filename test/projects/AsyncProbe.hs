module AsyncProbe where
import Control.Concurrent
import Control.Concurrent.Async
import Control.Exception
import System.IO.Error (ioeGetErrorString)

main = do
  gate <- newEmptyMVar
  xs <- mapConcurrently (\n -> if n == 0 then readMVar gate else putMVar gate 21 >> return n) [0,1 :: Int]
  print xs
  catch (mapConcurrently_ (\n -> if n == (1::Int) then ioError (userError "worker") else return ()) [0,1])
    (putStrLn . ioeGetErrorString)
