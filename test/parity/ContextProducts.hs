module ContextProducts where

-- Reuse a pair through recursion and forwarding; reorder it when the
-- callee's constraints have a different layout.
advance :: (Num a, Ord a) => Int -> a -> a -> a
advance n x y = if n <= 0 then x else
  let next = if x < y then x+2 else x-3
  in next `seq` advance (n-1) next y

forward :: (Num a, Ord a) => a -> a
forward x = advance 60000 x 7

reorder :: (Ord a, Num a) => a -> a
reorder x = advance 131 x 81

-- A source pair is lazy even when its components project from bottom.
keep :: (Int,Int) -> Int
keep p = (fst p,snd p) `seq` 23

invoke p a b = fst (snd p) a b
delayed p = const 42 (snd (snd p) :: Int)

main = do
  print (forward (11::Int),reorder (12::Int))
  print (forward (2^83::Integer),reorder (2^82::Integer))
  print (keep undefined)
  let p = (undefined,((\x y z -> x+y-z),undefined))
      q = (undefined,((\x -> if x then (+3) else (*4)),undefined))
  print (invoke p 21 17 (4::Int),invoke q False (10::Int))
  print (delayed undefined)
