module BufferBounds where
import Foreign
main = do
  p <- mallocBytes 3
  poke (p :: Ptr Double) 2.5
