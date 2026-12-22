module Reflection where

import Data.Typeable
import qualified Modules.Problem as P

data Problem = Problem deriving Typeable

asInt :: Typeable a => a -> Int
asInt x = maybe 0 id (cast x)

main = do
  print (typeOf (undefined :: Int))
  print (typeOf "")
  print (typeOf (undefined :: Maybe (Either Int Char)))
  print (P.inspect (undefined :: (Int,Bool) -> [Char]))
  print (typeOf Problem == P.inspect (P.Problem 0 ""))
  print (P.inspect (undefined :: String) == typeOf ['x'])
  print (asInt (123 :: Int), asInt 'x')
  print (maybe False (const True) (cast (undefined :: Char) :: Maybe Int))
