module IncorrectState where
import Control.Monad.State.Strict
bad :: State Int Bool
bad = get
main = print (runState bad 0)
