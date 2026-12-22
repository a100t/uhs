module SplitProbe where
import Data.List.Split

main = do
  print (splitOn "::" "::alpha::beta::::end::")
  print (splitOneOf ",;" "one,two;;three,")
  print (split (dropBlanks (oneOf ",")) ",a,,b,")
  print (split (keepDelimsL (onSublist "::")) "a::b::c")
  print (chunksOf 3 ([1..10] :: [Int]))
  print (splitPlaces ([2,0,3] :: [Int]) "abcde")
  print (splitPlacesBlanks ([1,9,2] :: [Int]) "abc")
  print (divvy 3 2 ([1..9] :: [Int]))
