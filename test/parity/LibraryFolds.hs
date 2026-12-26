module LibraryFolds where

import Control.Exception
import Data.Char (ord)
import qualified Data.List as L

data Fault = Fault Int deriving Show
instance Exception Fault

observe :: Int -> IO ()
observe x = catch (evaluate x >>= print) (\(Fault n) -> print n)

skip :: Int -> Int -> Int
skip n _ = n+1

choose :: Bool -> Int -> Int -> Int
choose b = if b then (-) else skip

advance :: Int -> Int -> Int -> Int
advance bias a x = a*11-x+bias

checks :: [Int] -> IO ()
checks xs = do
  print (L.foldl' (-) 19 xs,L.foldl' (*) 3 xs)
  print (L.foldl' (advance 2) maxBound (filter oddNumber xs))
  print (L.foldl' (choose True) minBound (map (\x -> x*3) xs))
  print (L.foldl' (\a x -> x:a) [] (map (\x -> (x+1,x-1)) xs))
  where oddNumber n = n `rem` 2 /= 0

-- Rejecting all items skips the step. The initial accumulator is strict
-- even if the first successful update would replace it.
faults :: Int -> [Int] -> IO ()
faults bad broken = do
  observe (L.foldl' undefined 8 (filter (const False) [bad,3]))
  observe (L.foldl' (choose False) 1 (map (const bad) [2,3,4::Int]))
  observe (L.foldl' (+) 0 (map (const bad) (1:broken)))
  observe (L.foldl' (+) 0 (filter (>0) (bad:broken)))
  observe (L.foldl' (*) 0 (map id [0,bad]))
  observe (L.foldl' skip 8 broken)
  observe (L.foldl' (\a x -> if x == 4 then bad else a) 0 (map (+1) [3]))
  observe (L.foldl' (\_ x -> x) bad [4])
  observe (L.foldl' (\_ x -> x) bad (filter (>2) [1,5]))
  observe (L.foldl' (\_ x -> x) bad (map fromEnum "xyz"))
  observe (L.foldl' (\_ x -> x) 0 [bad,4])
  observe (L.foldl' (\_ x -> x) bad [])

numbers :: Int -> [Int]
numbers 0 = []
numbers i = (i `rem` 37) : numbers (i-1)

sumOdd :: Int -> Int
sumOdd n = L.foldl' (+) 3 (filter (\x -> x `rem` 2 /= 0) (numbers n))

codes :: String -> Int
codes s = L.foldl' (\a c -> a * 97 - c) 7 (map fromEnum s)

main = do
  checks []
  checks [maxBound,1,minBound,-17,2305843009213693952,3]
  faults (throw (Fault 17)) (throw (Fault 23))
  print (sumOdd 1001,sumOdd 0)
  let text = concat (replicate 251 "\0\x80\x3bb\x1f680")
  print (codes text,L.foldl' (+) 0 (map ord (reverse text)))
  print (L.foldl' (-) 4 (map fromEnum [False,True,True]))
  print (L.foldl' (*) 1 (map (\n -> n+2) [1..35::Integer]))
  print (L.foldl' (+) 0.5 (filter (>0) [0.25,-1,0.75::Double]))
  let foldl' _ z _ = z
  observe (foldl' (+) 7 (throw (Fault 31) :: [Int]))
