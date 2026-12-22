module StateActions where
import qualified Control.Monad.State as L
import qualified Control.Monad.State.Strict as S
import Control.Monad (replicateM)

increment :: S.State Int Int
increment = do
  n <- S.get
  S.modify' (+1)
  return n

main = do
  print (S.runState (replicateM 5 increment) 10)
  print (L.runState (L.modify (+1) >> L.gets (*2)) (4::Int))
  print (L.evalState (L.state (\_ -> undefined) >> pure (3::Int)) ())
