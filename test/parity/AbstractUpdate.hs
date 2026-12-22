module AbstractUpdate where
import Fixtures.Abstract (Settings(left,right),defaults,inspect)
import qualified Fixtures.Abstract as Q (Settings(right))

main = do
  let right = 17
      s = defaults { left = 3, right = right }
  print (inspect s)
  print (inspect (s { Q.right = 20 }))
