module LayoutItems where
import Control.Monad (mapM_)

items :: [Int]
items = [ 3,
          case [x | x <- [1..4], x > 2] of
            y:_ -> y
            _ -> 0,
          9 ]
main = do
  mapM_ print items
  print (case head items of
           3 -> True
           _ -> False, last items)
