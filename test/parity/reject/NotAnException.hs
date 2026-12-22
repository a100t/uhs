module NotAnException where
import Control.Exception
data Token = Token deriving Show
main = throwIO Token
