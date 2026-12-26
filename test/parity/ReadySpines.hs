module ReadySpines where

import Control.Exception

data Fault = Fault Int deriving Show
instance Exception Fault

observe :: Int -> IO ()
observe x = catch (evaluate x >>= print) (\(Fault n) -> print n)

-- The left input is already built. Its elements and the appended tail
-- have independent demands, even when the result is shared or reversed.
check :: Int -> IO ()
check n = do
  let ready = reverse [1..n]
      rest = [0,-1,-2]
      joined = ready ++ rest
      scaled = map (\x -> n*3 - x) joined
  print (length joined,drop n joined,take 5 (reverse scaled),take 3 scaled)

main = do
  mapM_ check [0,1,7,8,9,15,16,17,31,32,33,255,256,257,512,513]
  let bad = throw (Fault 41) :: Int
      broken = throw (Fault 52) :: [Int]
      ready = reverse [bad,3,2,1]
      joined = ready ++ broken
      mapped = map (\x -> if x == 3 then throw (Fault 63) else x+1) joined
  observe (head mapped)
  observe (mapped !! 2)
  observe (joined !! 3)
  observe (mapped !! 4)
  observe (head (filter (\x -> if x == 1 then True else throw (Fault 74)) ready))
  observe (head (reverse (map (const 5) ready)))
  let ring = reverse [1,2,3::Int] ++ ring
      more = map (*3) (ring ++ broken)
  print (take 7 (drop 2049 more),take 5 more)
  let chunk = "A\0\x3bb\x1f680"
      text = concat (replicate 1025 chunk)
  print (map fromEnum (take 6 (reverse text)),length text)
