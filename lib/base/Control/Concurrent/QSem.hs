module Control.Concurrent.QSem (QSem,newQSem,waitQSem,signalQSem) where
import Control.Concurrent.MVar

-- The MVar serializes updates. A pair of lists is a FIFO of private
-- gates; never block on a gate while holding the semaphore's state.
data QSem = Sem (MVar (Int,[MVar ()],[MVar ()]))

newQSem :: Int -> IO QSem
newQSem n = if n < 0 then ioError (userError "newQSem: negative quantity") else fmap Sem (newMVar (n,[],[]))

waitQSem (Sem state) = do
  (n,front,back) <- takeMVar state
  if n > 0 then putMVar state (n-1,front,back) else do
    gate <- newEmptyMVar
    putMVar state (0,front,gate:back)
    takeMVar gate

signalQSem (Sem state) = do
  (n,front,back) <- takeMVar state
  case front of
    gate:rest -> putMVar gate () >> putMVar state (n,rest,back)
    [] -> case reverse back of
      gate:rest -> putMVar gate () >> putMVar state (n,rest,[])
      [] -> putMVar state (n+1,[],[])
