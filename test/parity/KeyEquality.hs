module KeyEquality where
import Data.List (nub,delete)

data Key = Key Int String
instance Eq Key where
  Key i _ == Key j _ = i == j

findKey :: Eq k => k -> [(k,v)] -> Maybe v
findKey = lookup

main = do
  let a = Key 1 "old"
      b = Key 1 "new"
      c = Key 2 "another"
  print (findKey b [(a,"first"),(b,"second")])
  print (b `elem` [a],notElem b [a],length (nub [a,b,c]),length (delete b [a,c]))
