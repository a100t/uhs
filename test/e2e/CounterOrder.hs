module CounterOrder where
import Control.Exception

data Fault = Fault Int deriving Show
instance Exception Fault

bad :: Int -> Int
bad n = throw (Fault n)

observe :: Int -> IO ()
observe v = catch (evaluate v >>= print) (\(Fault n) -> print n)

-- Simultaneous pure exceptions are imprecise. GHC 9.8.4 itself picks a
-- different exception at -O2 than at -O0. UHS keeps its ordinary order
-- when turning the loop into an affine jump: test the counter first.
count :: Int -> Int -> Int
count acc n = if n <= 0 then acc else count (acc+n) (n-1)

second :: Int -> Int -> Int
second a 0 = a
second a b = a+b

local :: Int -> Int -> Int -> Int
local i x y = let go k a b = if k == 0 then second a b else go (k-1) b a
              in go i x y

main = do
  let x = bad 11
      y = bad 22
  observe (count x y)
  observe (count 0 10000)
  observe (local 3 x y)
  observe (local 4 x y)
