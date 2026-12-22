{-# LANGUAGE BangPatterns #-}
module DemandOrder where
import Control.Exception

data Boom = Boom Int deriving Show
instance Exception Boom

later :: Int -> Int -> Int
later 0 _ = 42
later _ !y = y

choose :: Int -> Int -> Int
choose x y | x < 0 = y
           | otherwise = 12

ignore :: Int -> Int -> Int
ignore _ _ = 8

forceSecond :: Int -> Int -> Int
forceSecond x y = y `seq` x

forward :: Int -> Int -> Int
forward x y = forceSecond y x

observe :: Int -> IO ()
observe x = catch (evaluate x >>= print) (\(Boom n) -> print n)

main = do
  let bad = throw (Boom 17) :: Int
      other = throw (Boom 19) :: Int
  observe (later 0 (bad*3))
  observe (choose 5 (bad+8))
  observe (ignore (bad+7) (other-1))
  observe (forward (bad*5) (other+33))
  let partial = forceSecond (other+4)
  observe (partial `seq` 22)
  observe (let a = bad+3; b = other+4 in b `seq` a `seq` 0)
  observe (let a = b+1; b = 4 in a `seq` b `seq` a+b)
  observe (let ~(a,b) = undefined :: (Int,Int) in ignore (a+b) 0)
