module FrameReuse where

data Item = A String [Int] | B String | C

pick :: Int -> Item -> (Int -> String)
pick n v = let prefix = show (length [1..n]) ++ ":" in
  case v of
    A a (x:y:xs) | length xs > n -> \z -> prefix ++ a ++ show (x+y+z)
                 | sum xs == 0 -> \z -> prefix ++ show (y+z)
    A a (x:xs) -> let t = if x < n then sum xs else length xs
                  in \z -> prefix ++ a ++ show (t+z)
    A a [] -> \_ -> prefix ++ a
    B a | length a > n -> \_ -> prefix ++ a
        | otherwise -> \z -> a ++ show z
    C -> \_ -> prefix

main = do
  let xs = [1..1000]
      fs = map (pick 1000) [A "ok" xs,A "long" (xs ++ xs),A "empty" [],A "two" [7,8],B "b",C]
  print (map (\f -> f 13) fs)
  print (map (\f -> f 35) (reverse fs))
