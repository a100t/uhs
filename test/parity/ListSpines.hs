module ListSpines where
import Control.Exception

data Fault = Fault Int deriving Show
instance Exception Fault

observe :: Int -> IO ()
observe x = catch (evaluate x >>= print) (\(Fault n) -> print n)

-- Both portions of a map cell can escape independently. Retain the
-- head while forcing a distant tail and repeat in the other order.
stretch :: Int -> [Int]
stretch n = map (\i -> i*7-n) [1..n]

hold :: [Int] -> Int
hold (x:xs) = let end = last xs in end `seq` (x + end)

keep :: Int -> Bool
keep i = if i < 3000 then False else length (reverse [1..i]) > 4

main = do
  let bad = throw (Fault 61) :: Int
      broken = throw (Fault 72) :: [Int]
      suffix = [4,5,6::Int]
      append xs ys = xs ++ ys
  observe (hold (stretch 6000))
  print (take 3 (filter keep [1..3010]))
  observe (head (filter (const True) (bad:broken)))
  observe (head (map (const 33) (bad:broken)))
  observe (head (append [7] broken))
  observe (head (tail (append [7] broken)))
  print (append [] suffix,append [1] suffix,append [1,2] suffix)
  let ring = 2 : 3 : ring
  print (take 7 (filter (>2) (map (+1) ring)) :: [Int])
  print (take 4 (append ring broken))
  observe (head (filter (const True) [bad]))
  print (take 5 [4,4..10::Int],take 3 [7,5..] :: [Int])
  print (take 7 ['a','c'..],['z','x'..'s'])
  let hi = maxBound :: Int
      lo = minBound :: Int
  print ([hi-1..hi],[lo+6,lo+4..lo],[hi,lo..lo])
  print (take 4 [hi-2..],take 4 [lo+2,lo+1..])
