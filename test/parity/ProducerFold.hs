module ProducerFold where
import Control.Exception

data Fault = Fault Int deriving Show
instance Exception Fault

observe :: Int -> IO ()
observe x = catch (evaluate x >>= print) (\(Fault n) -> print n)

consume [] _ a = a
consume (x:xs) f a = let b = f a x in b `seq` consume xs f b

values :: Int -> Int -> [Int]
values n s | n <= 0 = []
           | n `rem` 4 == 1 = values (n-1) (s-3)
           | otherwise = (n+s) : values (n-1) (s*7-n)

levels :: Int -> [Int]
levels 0 = []
levels n = if n < 0 then n : levels (n+1) else (n*9) : levels (n-1)

digest :: Int -> Int
digest n = consume (filter (\x -> x < 100 || x `mod` 11 == 0) (values n 13)) (\a x -> a*19-x) 37

score :: Int -> Int
score n = consume (map (\v -> v*v-3) (levels n)) (\a x -> x-17*a) 1

-- The stop test demands both inputs, in reverse parameter order. Filtering
-- uses the item at that point in the pipeline, not its eventual value.
steps :: Int -> Int -> [Int]
steps lo hi = if hi < lo then [] else hi : steps (lo+1) (hi-1)

mix :: Int -> Int -> Int
mix a x = a*7-x

multi :: Int -> Int -> Int
multi lo hi = consume (map (\n -> n*n) (filter (<4)
                 (map (\n -> n `rem` 9) (filter (>0) (steps lo hi))))) mix 5

-- A later state argument is only conditionally demanded. A rejected
-- element with a partial field must not be evaluated speculatively.
short :: Int -> Int -> [Int]
short n x | n <= 0 || x == 1 = []
          | otherwise = x : short (n-1) (x+3)

-- The first element can be ignored. In particular the fold must not
-- move the failing field or an unused initial argument into a worker.
danger :: Int -> [Int]
danger n = if n <= 0 then [] else (10 `div` (n-2)) : danger (n-1)

main = do
  print (map digest [-1,0,1,14,1500])
  print (map score [-5,0,4,33])
  print [multi a b | a <- [-12,0,4],b <- [-2,1,10,91]]
  observe (consume (short 0 (throw (Fault 17))) mix 4)
  observe (consume (map (\x -> 7 `div` x) (filter (/=0) (steps (-4) 4))) (+) 0)
  observe (consume (filter (\x -> x == 0 || 9 `div` x > 0) (steps (-4) 4)) mix 7)
  observe (consume (map (\x -> x*7) (values 31 maxBound)) mix 1)
  observe (consume (values 0 (throw (Fault 3))) (+) 6)
  observe (consume (filter (const False) (danger 5)) (+) 7)
  observe (consume (map (const 42) (danger 3)) (+) 12)
  observe (consume (levels 3) (\_ x -> x) (throw (Fault 9)))
  observe (consume (filter (\_ -> throw (Fault 29)) (levels 1)) (+) (throw (Fault 19)))
  let xs = levels 400
  print (consume xs (+) 9, take 4 xs, consume (filter (>2) xs) (-) 0)
  print (fst ('x',digest undefined))
