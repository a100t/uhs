module Classes where

import Modules.Describe (Describe(..),Box(..),Flag(..))

both f g x y = f x ++ "/" ++ g y
main = do
  putStrLn (both describe describe On (Box 42))
  putStrLn (decorate (Box 7))
  putStrLn (decorate Off)
  putStrLn (describeList [On,Off,On])
