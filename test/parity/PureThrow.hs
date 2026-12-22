module PureThrow where
import Control.Exception

data Problem = Problem Int deriving Show
instance Exception Problem

failAt :: Int -> Int
failAt n = if n == 0 then throw (Problem 13) else 1 + failAt (n-1)

recover :: Problem -> IO Int
recover (Problem n) = return n

main = do
  let delayed = failAt 500
  print (fst (True,delayed))
  x <- catch (evaluate delayed `finally` putStrLn "cleanup") recover
  print x
  print (sum [1..1000] :: Int)
  catch (evaluate delayed) recover >>= print
  catch (throw (Problem 23)) recover >>= print
  catch (catch (evaluate (throw (Problem 5))) (\(Problem n) -> throw (Problem (n+1)))) recover >>= print
  catch (evaluate (length (1:throw (Problem 7) :: [Int]))) recover >>= print
