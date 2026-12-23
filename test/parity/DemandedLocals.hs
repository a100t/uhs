module DemandedLocals where
import Control.Exception

data Problem = Problem Int deriving Show
instance Exception Problem

bad :: Int -> Int
bad n = throw (Problem n)

observe :: Int -> IO ()
observe x = catch (evaluate x >>= print) (\(Problem n) -> print n)

-- Source order differs from both dependency and demand order. The
-- producer is shared, while the unselected arm of the case stays lazy.
combine :: Bool -> Int -> Int -> Int -> Int
combine use x y z =
  let answer = max sample (min (y+z) (sample+1))
      sample = if use then x else 17
  in answer `seq` (sample+answer)

later :: Int -> Int -> Int
later x y = let t = x+4
                p = y+2
            in if y < 0 then p else min t p

choose :: Bool -> Int -> Int -> Int
choose flag x y = let a = if flag then b+3 else 10
                      b = if flag then x else a+y
                  in a `seq` a+b

main = do
  observe (combine False (bad 1) 16 3)
  observe (combine True (bad 2) 42 10)
  observe (later (bad 3) (-4))
  observe (later (bad 4) 3)
  print (choose True 5 (bad 5),choose False (bad 6) 7)
  let f = min (bad 7)
  observe (f `seq` 19)
  observe (f 23)
  print (max 'a' 'b',min "a" "bc",min [4,2::Int] [4,3])
  print (min (2^86) (2^98) :: Integer)
  print (min 3.5 2.5,max 3.5 2.5 :: Double)
  let min x _ = x
  observe (min 8 (bad 8))
