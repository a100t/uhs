module StrictArms where
import Control.Exception

data Fault = Fault Int deriving Show
instance Exception Fault

data Input = Skip | Pair Int Int | Pick Bool Int Int

-- Only the chosen result is strict. An unsuccessful guard must leave
-- its arithmetic alone, including the right field of the pair.
step :: Int -> Input -> Int
step acc item =
  let result = case item of
        Skip -> acc
        Pair x y | x < 0 -> acc - x * 7
                 | x > 10 -> (acc + y) * (x - y)
        Pair x _ -> acc * 3 + x
        Pick flag x y -> if flag then min (x * 2) acc + x
                         else (y - acc) `quot` 3
  in result `seq` result

trial :: Maybe Int -> Int -> Int
trial m z =
  let r = case m of
        Just x | Just y <- if x > 0 then Just z else Nothing -> x + y*2
        _ -> 17
  in r `seq` r

observe :: Int -> IO ()
observe x = catch (evaluate x >>= print) (\(Fault n) -> print n)

order :: Char -> Char -> Int
order x y | x == y = 0
          | x < y = -1
          | otherwise = 1

main = do
  let bad = throw (Fault 41) :: Int
      edge = [minBound,-536870913,-536870912,536870911,536870912,maxBound] :: [Int]
      chars = ['\0','\x7f','\x80','\x3bb','\x10000','\x10ffff']
  print (map (\x -> step x (Pair 13 (x-1))) edge)
  print (map (step 7) [Skip,Pair (-2) bad,Pair 4 bad,Pick True 6 bad,Pick False bad 2])
  observe (step 5 (Pair 11 bad))
  observe (step 5 (Pick False bad bad))
  observe (trial (Just 0) bad)
  observe (trial (Just 2) bad)
  observe (const 9 (step bad (Pair bad bad)))
  print [order a b | a <- chars, b <- chars]
  print (map fromEnum [min '\x10ffff' '\0',max '\x80' '\x10000'])
