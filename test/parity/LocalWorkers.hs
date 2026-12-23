module LocalWorkers where

-- The same local source name occurs at several types. Only the first two
-- workers are closed Int functions, and one of them escapes as a PAP.
run :: Int -> Int -> Int
run x y =
  let step n a b = if n <= 0 then a-b else
        let next = if a < b then a+b else a-b
            lastA = a*7 + b
        in lastA `seq` next `seq` step (n-1) next lastA
  in step 170 x y

partial :: Int -> Int -> Int
partial n = let step i a = if i <= 0 then a else step (i-1) (a*i+3)
            in step n

capture :: Int -> Int -> Int
capture k = let step i a = if i <= 0 then a else step (i-1) (a+k)
            in step 70

choose :: Int -> Int -> Int
choose n x = let step i a = let v = if i < 0 then 12 else a+1 in v `seq` (v+v)
             in step n x

main = do
  print (map (run 14) [9,12,0,-3,minBound,maxBound])
  print (map (partial 7) [1,2,3])
  print (capture 8 9, capture 3 9, choose (-1) undefined)
