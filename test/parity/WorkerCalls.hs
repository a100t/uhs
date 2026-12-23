module WorkerCalls where

mix :: Int -> Int -> Int
mix a b = if a < 0 then a `div` 3 - b else if a == b then a+1 else a*13+b*7

scale :: Int -> Int
scale a = let r = a `mod` 257 in if r < 90 then r*11+a else r-2*a

other :: Int -> Int
other a = a-9

iterateWith :: Int -> (Int -> Int) -> Int -> Int
iterateWith 0 _ a = a
iterateWith n f a = let b = f a in b `seq` iterateWith (n-1) f b

alternate :: (Int -> Int) -> Int -> Int -> Int
alternate f n x = if n <= 0 then x else alternate scale (n-1) (f x)

combine :: Int -> Int -> Int
combine 0 a = a
combine n a = let x = mix a n
                  y = scale x + mix n x
              in x `seq` y `seq` combine (n-1) y

skip :: Int -> Int -> Int
skip x y = if x <= 0 then 77 else mix x y

main = do
  print (map (combine 20) [0,42,-7,minBound,maxBound])
  print (iterateWith 900 scale 23,iterateWith 0 undefined 14)
  let step = iterateWith 7
      f = mix 12
  print (step f 12,alternate f 10 8,alternate other 2 12,skip 0 undefined)
  print (mix (scale 10) (combine 4 3))
