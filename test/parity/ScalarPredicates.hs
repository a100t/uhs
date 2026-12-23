module ScalarPredicates where

-- The last comparison can fail, but the preceding guard can bypass it.
seek :: Int -> Int -> Int -> Bool
seek limit i x
  | i > limit = False
  | x `mod` i == 2 = True
  | otherwise = seek limit (i+1) x

between :: Int -> Int -> Int -> Bool
between lo hi x = if x < lo then False else x <= hi

step :: Int -> Int -> Bool
step 0 _ = True
step n x = if x < 0 then False else step (n-1) (x-2)

apply p x = if p x then "yes" else "no"

main = do
  print (seek (-1) 0 undefined, seek (-1) 0 42, step 0 undefined)
  print (between 0 undefined (-1))
  print (map (apply (seek 23 3)) [minBound,-9,0,1,2,12,19,maxBound])
  print (map (between (-3) 7) [-4,-3,5,7,8])
  print (step 50000 100001,step 50000 99997)
  let user x = x == 'b'
  print (map user "abc")
