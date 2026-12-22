module Displays where

main = do
  print ([] :: [Int])
  print ("" :: String)
  print (filter (>9) [1..4])
  print ([[],[1,2],[]] :: [[Int]])
  print ["","a"]
  print (True,42,'a')
  print ([("abc",[])] :: [(String,[Int])])
