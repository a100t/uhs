module Permutations where
import Data.List (permutations)

main = do
  print (permutations "abcd")
  print (permutations "aba")
  print (permutations "")
  print (map (take 3) (take 6 (permutations ('a':'b':'c':undefined))))
