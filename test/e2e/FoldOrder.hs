module FoldOrder where

import Control.Exception
import qualified Data.List as L

data Fault = Fault Int deriving Show
instance Exception Fault

observe :: Int -> IO ()
observe x = catch (evaluate x >>= print) (\(Fault n) -> print n)

-- Two competing pure exceptions: GHC 9.8.4 can choose different ones
-- with optimization. Pin the UHS order in both modes: inspect the spine,
-- force the seed, then finish each update before entering the next tail.
faults :: Int -> [Int] -> IO ()
faults bad broken = do
  observe (L.foldl' (\a x -> if x == 4 then bad else a) 0 (map (+1) (3:broken)))
  observe (L.foldl' (+) bad broken)
  observe (L.foldl' (+) bad (filter (>0) (throw (Fault 29):broken)))
  observe (L.foldl' (throw (Fault 31)) bad [1::Int])

main = faults (throw (Fault 17)) (throw (Fault 23))
