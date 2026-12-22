module SccProbe where
import Lib.Scc (scc)
import Data.List (sort)

main = do
  let graph = [(0,[1]),(1,[2]),(2,[1,3]),(3,[])] :: [(Int,[Int])]
  print (map sort (scc graph))
