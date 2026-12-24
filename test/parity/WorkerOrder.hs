module WorkerOrder where
import Control.Exception

data Fault = Fault Int deriving Show
instance Exception Fault

bad :: Int -> Int
bad n = throw (Fault n)

observe :: Int -> IO ()
observe v = catch (evaluate v >>= print) (\(Fault n) -> print n)

-- Every successful path needs both values. The first pattern test is
-- nevertheless on the second argument, not the first one.
second :: Int -> Int -> Int
second a 0 = a
second a b = a+b

ordered :: Int -> Int -> Int -> Int
ordered flag a b = if flag == 0 then second a b else second b a

test :: Int -> Int -> Bool
test a 0 = a < 0
test a b = a < b

local :: Int -> Int -> Int -> Int
local i x y = let go k a b = if k == 0 then second a b else go (k-1) b a
              in go i x y

wide :: Integer -> Integer -> Integer
wide a 0 = a
wide a b = a+b

observeWide :: Integer -> IO ()
observeWide v = catch (evaluate v >>= print) (\(Fault n) -> print n)

main = do
  let x = bad 11
      y = bad 22
  observe (second x y)
  observe (ordered 0 x y)
  observe (ordered 1 x y)
  observe (if test x y then 1 else 0)
  -- The simultaneous-failure cases for this loop live in CounterOrder:
  -- GHC's choice there varies with optimization level.
  observe (local 3 x 4)
  observe (local 4 9 y)
  observe (local 20 12 34)
  observeWide (wide (throw (Fault 33)) (throw (Fault 44)))
  observeWide (wide (2^87) (2^71))
  observe (second 19 y)
  observe (ordered 0 9 11)
