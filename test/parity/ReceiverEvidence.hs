module ReceiverEvidence where
import Modules.Render

data Down = Down Int deriving Eq
instance Ord Down where
  compare (Down x) (Down y) = compare y x

combine :: (Render a,Render b) => a -> b -> String
combine a b = render b ++ decorated a

combineAll :: Render a => [a] -> String
combineAll xs = concatMap render xs

main = do
  putStrLn (combine Red 'z')
  putStrLn (combineAll [Red,Blue,Blue])
  print (Down 1 > Down 2, Down 1 <= Down 2)
  print (compare (Down 1) (Down 2))
  print (min (Down 1) (Down 2) == Down 2)
