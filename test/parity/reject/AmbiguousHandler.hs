module AmbiguousHandler where
import Control.Exception
main = catch (return ()) (\_ -> return ())
