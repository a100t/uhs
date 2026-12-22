module CompositionProbe where
import Data.Composition
import Prelude

main = do
  print (((+1) ∘ (*2)) 20)
  print (((*2) .: (+)) 9 12)
  print (compose3 (+1) (\a b c -> a + b * c) 1 5 8)
  print ((length .: map) (+1) [1..40])
  print (compose6 (+1) (\a b c d e f -> a + b + c + d + e + f) 1 2 3 4 5 6)
