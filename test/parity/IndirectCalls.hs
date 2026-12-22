module IndirectCalls where

apply2 f x y = f x y
apply3 f a b c = f a b c
apply4 f a b c d = f a b c d

combine a b c d = (a,b,c,d)
choose b = if b then combine else (\a x y z -> (z,y,x,a))

-- Deliberately change the number of remaining arguments at each call.
layers x = if x then (\y -> const (\a b -> y+a-b)) else (\y z a b -> a+b)

rotate :: Int -> String -> (String,String,String)
rotate n suffix =
  let loop 0 a b c = (a,b,c)
      loop i a b c =
        let next = if i `mod` 103 == 0 then take 7 (suffix ++ a) else a
        in next `seq` loop (i-1) b c next
  in loop n "a" "b" "c"

main = do
  let f = choose False
      part = apply2 f "A" "B"
  print (apply2 part "C" "D")
  print (apply3 (f 1) 2 3 (4::Int))
  print (apply4 (layers True) 12 undefined 5 (2::Int))
  print (apply3 const (+1) undefined (7::Int))
  print (apply2 (\a _ -> a) 'x' (undefined + (1::Int)))
  print (rotate 30002 "ok")
