{-# LANGUAGE BangPatterns #-}
module ShortCircuit where
import Control.Exception

data Fault = Fault Int deriving Show
instance Exception Fault

observe :: Int -> IO ()
observe x = catch (evaluate x >>= print) (\(Fault n) -> print n)

select :: Bool -> Bool -> Bool -> Int
select a b c | not (a || b) && c = 11
             | a && (not b || c) = 22
             | b || (c && not a) = 33
             | otherwise = 44

choose :: Bool -> Bool -> Bool -> Int
choose a b c = if (a && not b) || (not a && c) then 7 else 19

-- The right-hand call passes its result unchanged, but a false left
-- operand must still avoid entering the next element of the list.
allOf :: (Int -> Bool) -> [Int] -> Bool
allOf p xs = case xs of
  [] -> True
  v:vs -> p v && allOf p vs

advance :: Int -> Int -> Int
advance n v =
  let dead = dead + 1 :: Int
      !check = if n < 0 then throw (Fault 91) else 0 :: Int
      next = if n `rem` 3 == 1 && (v > 4 || n < 5) then v-3 else v+7
  in if n <= 0 then v else next `seq` advance (n-1) next

route :: [Int] -> Int
route xs =
  let dead x = also x
      also x = dead x
      keep ys = more ys 0
      more ys n = case ys of
        [] -> n
        a:as -> if a < 0 || (a > 0 && a `mod` 3 == 0) then keep as else more as (n+1)
  in keep xs

main = do
  let bad = throw (Fault 83) :: Bool
      bits = [True,False]
  print [(select a b c,choose a b c) | a <- bits,b <- bits,c <- bits]
  observe (choose True False bad)
  observe (choose False bad False)
  observe (select True False bad)
  observe (select False bad True)
  observe (advance (-1) 10)
  observe (advance 1901 130)
  print (route [1..2000])
  print (allOf (>0) (0:undefined),allOf (>0) [1..300])
  let (&&) a b = if a then not b else b
  print (if False && True then 1 else 0 :: Int)
