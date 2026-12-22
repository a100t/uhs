module Modules.Combine (Combine((<+>)),Value(..)) where

class Combine a where
  (<+>) :: a -> a -> a

data Value = Value Int

instance Combine Value where
  Value x <+> Value y = Value (x+y)
