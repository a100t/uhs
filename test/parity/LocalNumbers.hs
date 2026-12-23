module LocalNumbers where

-- The counter and accumulator have independent numeric constraints.
-- The accumulator must not default to machine arithmetic when both are
-- represented by small integers on entry.
larger :: Integer -> Integer
larger n = let step a b = if a <= 0 then b else step (a-1) (b*b+1)
           in step 5 n

mixed :: Int -> Integer -> (Int,Integer,Integer,Int)
mixed x y = let pair a b = (a*a+1,b*b-1)
                p = pair x y
                q = pair y x
            in (fst p,snd p,fst q,snd q)

main = do
  print (larger 42)
  print (mixed 11000000000 12000000000)
