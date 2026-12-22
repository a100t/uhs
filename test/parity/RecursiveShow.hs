module RecursiveShow where
import qualified Data.Map as M

data Branch a = Node a [Branch a]
instance Show a => Show (Branch a) where
  showsPrec p (Node v []) = shows v
  showsPrec p (Node v children) = shows v . showList children

main = do
  let b = Node (1::Int) [Node 2 [Node 3 []],Node 4 []]
      m = M.fromList [('x',b),('y',Node 5 [])]
  print b
  putStrLn (shows m "!")
  putStrLn (showsPrec 11 m "!")
  print (m M.! 'x')
  print ((M.!) m 'y')
  print (M.adjust (const b) 'y' m)
