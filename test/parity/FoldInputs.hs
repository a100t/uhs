module FoldInputs where
import Control.Exception

data Problem = Problem Int deriving Show
instance Exception Problem

observe :: Int -> IO ()
observe n = catch (evaluate n >>= print) (\(Problem i) -> print i)

walk f xs a = case xs of
  [] -> a
  y:ys -> let v = f a y in v `seq` walk f ys v

loop [] z _ = z
loop (x:xs) a f = let b = f a x in b `seq` loop xs b f

-- Similar-looking lazy and reversed steps must preserve their own order.
lazy _ z [] = z
lazy f a (x:xs) = lazy f (f a x) xs
back _ z [] = z
back f a (x:xs) = let b = f x a in b `seq` back f b xs

main = do
  let bad = throw (Problem 39) :: Int
      broken = throw (Problem 55) :: [Int]
      replace _ x = x
      inc a _ = a+1
      src = [1..2000::Int]
  observe (walk inc (map (const bad) src) 0)
  observe (walk replace (filter (>2) src) bad)
  observe (walk undefined (filter (const False) src) 19)
  observe (walk replace (map id [bad,8]) 0)
  observe (loop (map (+1) (3:broken)) 0 (\a b -> if b == 4 then bad else a))
  observe (loop (filter (const True) [bad,3]) 2 inc)
  observe (loop (filter (>1) src) 42 (\a b -> (a-b) `mod` 47))
  observe (lazy replace 0 (map id [bad,8]))
  observe (back (-) 7 (map (+2) [1..13::Int]))
  print (walk (\a x -> x:a) (filter (> 'c') "barcode") [])
  print (loop (map (\n -> (n,n+1)) [2..14::Int]) [] (\a b -> b:a))
