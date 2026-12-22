module Stress where

sumAcc xs acc = case xs of
  [] -> acc
  x : rest -> let next = acc + x in seq next (sumAcc rest next)

main = do
  let ys = [1..50000]
  print (length ys)
  print (length [1..100000])
  print (length ys)
  print (sumAcc [1..100000] 0)
  print (length (map (\x -> x + 1) [1..30000]))
  print (length (concatMap (\x -> [x, x]) [1..10000]))
