module RuntimeFunctions where
import Control.Exception

data Fault = Fault Int deriving Show
instance Exception Fault

observe :: Int -> IO ()
observe n = catch (evaluate n >>= print) (\(Fault i) -> print i)

type Op = Int -> Int -> Int

choose :: Bool -> Op
choose flag = if flag then (\a b -> a*5-b) else (\a b -> b+a*3)

rotate :: Int -> Op -> Op -> Int -> Int
rotate 0 _ _ x = x
rotate n f g x = let t = f n x in t `seq` rotate (n-1) g f t

-- Distinct arities within one worker. A returned PAP and an environment
-- closure must also work when neither is an eligible unboxed callback.
step :: (Int -> Int) -> Int -> Op -> Int -> Int
step f i g a = if i <= 0 then a else
  let next = g (f a) i in next `seq` step f (i-1) g next

partial :: Bool -> Int -> Int -> Int
partial p a b = if p then a+b else b-a

ignore :: Int -> Int -> Int
ignore _ b = b

main = do
  let f = choose False
      g = choose True
      trap = throw (Fault 31) :: Op
      bump = \i -> i*13-1
      captured n = \i -> i+n
  observe (rotate 0 trap g 8)
  observe (rotate 1 f trap 8)
  observe (rotate 2 f trap 8)
  observe (rotate 20000 f g maxBound)
  observe (rotate 173 (partial True) f 11)
  observe (step bump 5000 g minBound)
  observe (step (captured 42) 10 f 17)
  observe (step (throw (Fault 35)) 20 ignore 13)
  observe (step bump 2 g (throw (Fault 41)))
  observe (step undefined 0 undefined 22)
