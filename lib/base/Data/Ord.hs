module Data.Ord (Down(..),comparing) where
newtype Down a = Down { getDown :: a } deriving Eq
comparing :: Ord b => (a -> b) -> a -> a -> Ordering
comparing f a b = compare (f a) (f b)
