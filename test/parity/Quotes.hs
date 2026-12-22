module Quotes where
import Language.Haskell.TH.Syntax
import Language.Haskell.TH.Quote
import Data.IORef

quoter :: QuasiQuoter
quoter = QuasiQuoter { quoteExp = lift
                     , quotePat = \s -> pure (LitP (StringL s))
                     , quoteType = \s -> pure (ConT (mkName s))
                     , quoteDec = \s -> pure [SigD (mkName s) (ConT (mkName "Int"))] }

main = do
  r <- newIORef (0::Int)
  let q = do { runIO (modifyIORef r (+1)); quoteExp quoter "test" }
  readIORef r >>= print
  runQ q >>= print
  runQ q >>= print
  readIORef r >>= print
  runQ (quotePat quoter "abc") >>= print
  runQ (quoteType quoter "Int") >>= print
  [SigD n _] <- runQ (quoteDec quoter "field")
  putStrLn (nameBase n)
  runQ (lift (1.25::Double)) >>= print
  runQ (lift (0.1::Float)) >>= print
