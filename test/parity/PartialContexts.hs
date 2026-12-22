module PartialContexts where
data Role
type Wrapped = Tagged Role
data Tagged p a = Tagged a
data Pair a b = Pair a b
class Label a where
  label :: a -> String
instance Label Int where
  label i = show i
instance Label a => Label (Tagged p a) where
  label (Tagged x) = label x
instance Label a => Label (Pair a b) where
  label (Pair a _) = label a
instance Label (Either a b) where
  label (Left _) = "left"
  label (Right _) = "right"
main = do
  putStrLn (label (Tagged 42 :: Wrapped Int))
  putStrLn (label (Pair (7::Int) undefined))
  putStrLn (label (Right (id :: String -> String)))
