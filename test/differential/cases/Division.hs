module Division where

emit x y = do
  print (x `quot` y)
  print (x `rem` y)
  print (x `div` y)
  print (x `mod` y)

main = do
  emit 17 5
  emit 17 (-5)
  emit (-17) 5
  emit (-17) (-5)
  emit 16 5
  emit (-16) 5
  emit 0 (-5)
