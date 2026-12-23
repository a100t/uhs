module ConstructorCases where
import Control.Exception

data Fault = Fault Int deriving Show
instance Exception Fault

observe :: Int -> IO ()
observe n = catch (evaluate n >>= print) (\(Fault i) -> print i)

data Packet = End | Pair Int !Int | Single !Int

packet :: Int -> Int -> Int -> Packet
packet tag x y = if tag == 0 then End else if tag < 0 then Single x else Pair x y

readPacket :: Int -> Int -> Int -> Int
readPacket tag x y = case packet tag x y of
  Single v -> v+1
  End -> 17
  Pair _ v -> v+v

-- The default branch still demands the outer constructor. An irrefutable
-- first row, on the other hand, must not demand even the branch condition.
other :: Int -> Int
other x = case Pair 12 x of
  End -> 0
  _ -> 5

guarded :: Int -> Int
guarded x = case Pair x 3 of
  Pair 0 v -> v
  Pair a b | a < b -> b-a
  whole@(Pair _ _) -> case whole of Pair n m -> n*m
  _ -> 100

data Box a = Box a

share :: Int -> Int
share n = case Box (map (+1) [1..n]) of Box xs -> sum xs + length xs

apply :: Int -> Int -> Int
apply x = case Box (\y -> x-y) of Box f -> f

walk :: Int -> Int -> Int
walk n a = case (if n <= 0 then End else Pair a (n-1)) of
  Pair b k -> walk k (b+k)
  _ -> a

main = do
  let bad = throw (Fault 71) :: Int
  observe (readPacket 0 bad bad)
  observe (readPacket 1 bad 23)
  observe (readPacket (-1) 12 bad)
  observe (readPacket 1 22 bad)
  observe (other bad)
  observe (case packet bad bad bad of _ -> 41)
  observe (case Pair bad bad of ~(Pair _ _) -> 42)
  observe (case (bad,7) of (_,y) -> y)
  print (map guarded [0,1,4])
  print (share 4000,apply 8 3,walk 1200 4)
