module BadQuote where
import Language.Haskell.TH.Syntax
bad :: Q Pat
bad = lift (1.25 :: Double)
main = runQ bad >>= print
