module Single where

scale :: Float -> Int -> Float
scale x n = (x + 1) * fromIntegral n

main = do
  print (scale 16777216.0 1 == 16777216)
  print (scale 0.1 3)
  print ((1 / 3) :: Float)
  print (round (2.5 :: Float) :: Int)
  print (round (-3.5 :: Float) :: Int)
  print (round (fromIntegral (80 :: Int) * (0.8 :: Float)) :: Int)
