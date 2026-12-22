module PrimesProbe where

import Data.Numbers.Primes

main = do
  print (take 20 (primes :: [Int]))
  print ((wheelSieve 3 :: [Int]) !! 999)
  print (map isPrime ([0,1,2,21,997] :: [Int]))
  print (primeFactors (123456 :: Int))
