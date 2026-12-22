module RenderFields where

data Key = Key Int
instance Show Key where
  show (Key i) = "k" ++ show i

data Table a = Table [(Key,[(Key,a)])]
instance Show a => Show (Table a) where
  show (Table entries) = show entries

main = do
  let k = Key 5
  print (Table [(k,[(Key 7,'a')]),(Key 3,[])])
  print [(k,"",[Key 9,k])]
  print (Table [(k,[(k,Key 11)])])
