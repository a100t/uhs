module DeepDemand where

-- A lazy chain with deferred operands on both sides of strict primitives.
chain :: Int -> Int -> Int
chain n a = if n <= 0 then a else
  chain (n-1) (((a `rem` (-127)) + n) `div` (-3))

-- The conditional callback prevents replacing the recursion with a
-- first-order numeric worker. Forcing a recursive result and then doing
-- arithmetic with it should not need one native stack frame per element.
count :: (Int -> Bool) -> Int -> Int
count f n = if n <= 0 then 0 else if f n then
  let r = count f (n-1) in r `seq` (2+r)
  else count f (n-1)

ignore :: Int -> Int
ignore _ = 43

main = do
  print (chain 80000 37)
  print (count (\i -> i `rem` 3 /= 1) 100000)
  print (ignore (1 `quot` 0))
  print (map (\x -> (x `quot` (-5),x `rem` (-5),x `div` (-5),x `mod` (-5))) [minBound,-3,2,maxBound::Int])
