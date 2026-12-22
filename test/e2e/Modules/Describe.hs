module Modules.Describe (Describe(..), Box(..), Flag(..)) where

class Describe a where
  describe :: a -> String
  decorate :: a -> String
  decorate x = "[" ++ describe x ++ "]"
  describeList :: [a] -> String
  describeList = concatMap decorate

data Box = Box Int
data Flag = Off | On

instance Describe Box where
  describe (Box n) = show n

instance Describe Flag where
  describe On = "on"
  describe Off = "off"
