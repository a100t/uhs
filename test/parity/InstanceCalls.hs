module InstanceCalls where

reduce :: (Num a,Ord a) => a -> a -> a -> a
reduce x y z | x <= 0 = z
             | otherwise = let w = z*y+x in w `seq` reduce (x-1) y w

scale :: Num a => Int -> a -> a
scale 0 a = a
scale n a = let r = a*3+1 in r `seq` scale (n-1) r

indirect :: (Ord a, Num a) => a -> a -> a
indirect x = reduce x 11

main = do
  print (reduce 21 37 5 :: Int,reduce 21 37 5 :: Integer)
  print (reduce 0 undefined 13 :: Int)
  print (indirect 19 3 :: Int,indirect 19 3 :: Integer)
  print (scale 64 8 :: Int,scale 64 8 :: Integer)
  let fixed = reduce (7::Int) 9
  print (map fixed [1,3,5])
