module ExceptionWithoutShow where
import Control.Exception
data Token = Token
instance Exception Token
main = return ()
