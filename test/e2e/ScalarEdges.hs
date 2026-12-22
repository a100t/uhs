module ScalarEdges where

lo = -9223372036854775808
hi = 9223372036854775807

inc x = x + 1
signed x = if x < 0 then x - 1 else x + 1
flipArgs n x y = if n <= 0 then x - y else flipArgs (n-1) y x
deep n = if n <= 0 then 0 else n + deep (n-1)
-- A deep unbalanced tree grows the pending-subtree stack. A second
-- invocation verifies that returning restores the runtime stack pointer.
branch n bias = if n <= 0 then bias else branch (n-1) bias + branch 0 (bias+1)
combine a b = a * 3 - b
total a b = foldr (+) 5 (map inc [a..b])

main = do
  print (signed lo)
  print (signed hi)
  print (flipArgs 100001 lo hi)
  print (deep 100000)
  print (deep 50)
  print (combine (deep 50000) (lo + 1))
  print (total (-2) 2)
  print (total (hi-1) hi)
  print (total lo (lo+1))
  print (total hi lo)
  print (branch 100000 7)
  print (branch 9 2)
