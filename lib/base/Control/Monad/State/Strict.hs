module Control.Monad.State.Strict
  ( State, MonadState(..), runState, evalState, execState
  , module Control.Monad, module Control.Monad.Trans.Class ) where
import Control.Monad
import Control.Monad.Trans.Class
import Uhs.State

newtype State s a = State { runState :: s -> (a,s) }
eff_state = State
evalState f s = fst (runState f s)
execState f s = snd (runState f s)
eff_get = State (\s -> (s,s))
eff_put s = State (\_ -> ((),s))
eff_gets f = State (\s -> (f s,s))
eff_modify f = State (\s -> ((),f s))
eff_modify' f = State (\s -> let t = f s in seq t ((),t))

instance Functor (State s) where
  fmap f action = State (\s -> case runState action s of (x,t) -> (f x,t))
instance Applicative (State s) where
  pure x = State (\s -> (x,s))
  (<*>) = ap
instance Monad (State s) where
  action >>= k = State (\s -> case runState action s of (x,t) -> runState (k x) t)
