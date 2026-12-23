module PackedData where
import Control.Exception

data Fault = Fault Int deriving Show
instance Exception Fault
data Item = Missing | One Int | Two Int Int | Strict !Int Int

ignore :: Item -> Int
ignore _ = 19

pass :: Item -> Int -> Int
pass Missing n = n
pass (One a) n = a+n
pass (Two a b) n | a < 0 = b-n
pass (Two a b) n = a+b+n
pass (Strict _ b) n = b+n

check :: Int -> IO ()
check n = catch (evaluate n >>= print) (\(Fault i) -> print i)

-- Reuse fields after other arguments have allocated and moved the heap.
go :: Int -> [Item] -> [Item]
go 0 acc = acc
go n acc = let next = if n `mod` 2 == 0 then Two n n else One n
           in go (n-1) (next:acc)

wrap :: Item -> Item
wrap a = a

-- A failed guard can collect before the next row uses the same constructor.
select :: Item -> Int
select (Two n _) | length [1..n] == 0 = 1
select (Two _ v) = v
select _ = 3

lazyFirst :: Item -> Item -> Int
lazyFirst _ Missing = 42
lazyFirst (Two v _) _ = v
lazyFirst _ _ = 19

main = do
  let bad = throw (Fault 99) :: Int
      partial = Strict bad
  check (ignore (Strict bad 1))
  check (ignore (Two bad bad))
  check (pass (wrap (Two (-3) 8)) 1)
  check (partial `seq` 13)
  check (pass (partial 5) 1)
  check (pass (wrap (Strict bad 5)) 1)
  check (select (Two 4000 (throw (Fault 12))))
  check (lazyFirst (Strict bad 3) Missing)
  let xs = go 4000 []
      ring = Two 1 4 : ring
  print (sum (map (\x -> pass x 2) xs),length xs)
  print (map (\x -> pass x 7) (take 6 ring))
  let wide = (xs,1234567890123456789::Int,xs,reverse xs,xs,ring)
  print (case wide of (a,n,b,c,d,e) -> (length a,n,length b,length c,length d,length (take 4 e)))
