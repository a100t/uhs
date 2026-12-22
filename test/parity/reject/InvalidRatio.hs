module InvalidRatio where
import Data.Ratio
bad :: Ratio Double
bad = 1 % 2
main = print bad
