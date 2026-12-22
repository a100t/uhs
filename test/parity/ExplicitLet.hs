module ExplicitLet where

f x = let a = let { b = x + 1; c = b * 2 } in c + 3
          d = a + 4
      in a + d

main = do
  let { r = 3; s = 4 }
  print (f (r + s) :: Int)
  print (let { a = 4; b = a + 5 } in b :: Int)
