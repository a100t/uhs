module FoldWorkers where
import Control.Exception

data Fault = Fault Int deriving Show
instance Exception Fault

observe :: Int -> IO ()
observe x = catch (evaluate x >>= print) (\(Fault n) -> print n)

reduce _ a [] = a
reduce f a (x:xs) = let b = f a x in b `seq` reduce f b xs

mix :: Int -> Int -> Int
mix acc item = acc*257-item

-- Test the item before looking at the accumulator.
itemFirst :: Int -> Int -> Int
itemFirst acc 0 = acc
itemFirst acc item = acc+item

-- The step is forced on every iteration, but it can discard either input.
replace :: Int -> Int -> Int
replace _ b = b

leave :: Int -> Int -> Int
leave a _ = a

vary :: Bool -> Int -> Int -> Int
vary flag = if flag then mix else replace

main = do
  let bad = throw (Fault 71) :: Int
      boom = throw (Fault 83) :: Int
      src = [1..6000::Int]
      reject _ = False
      accept _ = True
  observe (reduce mix 42 (filter reject [bad]))
  observe (reduce mix bad (filter (\x -> x > 0) [boom]))
  observe (reduce itemFirst bad (map (const boom) [1::Int]))
  observe (reduce leave 27 (map (const bad) src))
  observe (reduce (vary False) bad (filter accept [21]))
  observe (reduce (vary True) maxBound (filter (\x -> x `mod` 11 > 4) src))
  observe (reduce mix minBound (map (\x -> length (replicate (x `mod` 13) x)) src))
  observe (reduce (\a b -> a*33+b) 11 (map (\x -> x-5) src))
  observe (reduce mix 19 (map (\x -> if x == 29 then bad else x) src))
  print (reduce (\a b -> a*b+1) 1 (filter accept [1..30::Integer]))
