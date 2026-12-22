-- Deterministic machine-word hash. Hashable does not promise identical
-- hashes across implementations or versions. Include list lengths to
-- preserve the boundaries between adjacent variable-length fields.
module Data.Hashable (Hashable(..)) where
import Data.Bits (xor)
import Data.List (foldl')

class Hashable a where
  hashWithSalt :: Int -> a -> Int
  hash :: a -> Int
  hash x = hashWithSalt (-3750763034362895579) x

mix :: Int -> Int -> Int
mix h x = (h `xor` x) * 1099511628211

instance Hashable Int where
  hashWithSalt = mix
instance Hashable Char where
  hashWithSalt h c = mix h (ord c)
instance Hashable Bool where
  hashWithSalt h b = mix h (if b then 1 else 0)
instance Hashable a => Hashable [a] where
  hashWithSalt h xs = mix (foldl' hashWithSalt h xs) (length xs)
instance (Hashable a, Hashable b) => Hashable (a,b) where
  hashWithSalt h (x,y) = hashWithSalt (hashWithSalt h x) y
