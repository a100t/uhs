module Sharing where

bottom x = error "unused"
nan = 0.0 / 0.0

main = do
  print (nan == nan)
  let nested = [[nan]]
  print (nested == nested)
  print ((const 42 . bottom) 'x')
  _ <- return undefined
  _ <- fmap bottom (return 0)
  print (length ['z','y'..'a'])
  print (length ['\x10ffff'..'\x10ffff'])
  print (length "ab\0cd")
  print (fromEnum ("\0\x1234" !! 1))
  print (1.0000000000000002 > 1.0)
