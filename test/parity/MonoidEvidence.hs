module MonoidEvidence where

import Data.Monoid

data Budget = AtMost Int | Unlimited deriving Show
instance Semigroup Budget where
  AtMost x <> AtMost y = AtMost (x+y)
  _ <> _ = Unlimited
instance Monoid Budget where
  mempty = AtMost 0

combine :: Monoid m => (a -> m) -> [a] -> m
combine f xs = foldr (\x z -> f x <> z) mempty xs

type Reordered a b = ([b],a)

pick :: Ord a => Reordered a Char -> Reordered a Char -> a
pick (x,a) (y,b) = if a < b then a else b

label :: Show a => String -> a -> String
label s a = s ++ show a

display :: (Applicative m, Show a) => a -> m String
display x = pure (label "value: " x)

main = do
  print (combine AtMost [2,3,5])
  putStrLn (label "items: " (mconcat [AtMost 10,AtMost 20]))
  print (mappend Unlimited mempty)
  print (getAny (combine Any (True:undefined)))
  print (getAll (mconcat [All True,All False]))
  print (appEndo (combine Endo [(+1),(*2)]) (3::Int))
  print (pick ("a",6::Int) ("b",4))
  display (AtMost 9) >>= putStrLn
