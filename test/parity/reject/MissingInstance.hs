module Main where
class Render a where
  render :: a -> String
instance Render a => Render [a] where
  render xs = concatMap render xs
main = putStrLn (render [True,False])
