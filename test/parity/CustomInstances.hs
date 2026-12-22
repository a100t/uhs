module CustomInstances where

data Key = Key Int String

instance Eq Key where
  Key a _ == Key b _ = a == b

instance Show Key where
  showsPrec d (Key x _) = ("key:" ++) . shows x

main = do
  let a = Key 3 "left"
  let b = Key 3 (error "unused")
  print (a == b)
  print (a /= Key 4 "right")
  print a
  putStrLn (shows b "!")
