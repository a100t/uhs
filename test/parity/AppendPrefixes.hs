module AppendPrefixes where
import Control.Exception

data Failure = Failure Int deriving Show
instance Exception Failure

data Secret = Secret Int
instance Show Secret where
  show _ = "hidden"
  showsPrec _ _ suffix = "alternative" ++ suffix

data Box a = Box a
instance Show a => Show (Box a) where
  show (Box x) = "box " ++ show x
  showsPrec n (Box x) suffix = show n ++ ":" ++ show x ++ suffix

observe :: Int -> IO ()
observe x = catch (evaluate x >>= print) (\(Failure i) -> print i)

row :: Int -> String -> String
row n rest = "id=\"" ++ show n ++ "\"\t\0\x3bb\x1f680\n" ++ rest

logRows :: Int -> String -> String
logRows 0 end = end
logRows n end = row (n - 350) (logRows (n-1) end)

prefix x y end = [x, y, x+1] ++ end

main = do
  let bad = throw (Failure 11) :: Int
      tailError = throw (Failure 22) :: [Int]
      textError = throw (Failure 33) :: String
      xs = prefix 7 bad tailError
  observe (head xs)
  observe (xs !! 1)
  observe (xs !! 2)
  observe (xs !! 3)
  observe (length (take 3 xs))
  observe (fromEnum (head (row bad textError)))
  observe (fromEnum (head (show bad ++ textError)))
  observe (length (show (minBound :: Int) ++ textError))
  observe (length ("" ++ textError))
  let ring = [1,2,3::Int] ++ ring
      loop = "\0\x1f680!" ++ loop
  print (take 11 ring,map fromEnum (take 8 loop))
  print (map fromEnum (row minBound "?\\"))
  print (show (Secret bad) ++ "!",shows (Secret bad) "!")
  print (show (Box True) ++ "!",shows (Box True) "!",showsPrec 4 (Box True) "!")
  print (shows (maxBound :: Int) "OK",shows True " done")
  let end = reverse (replicate 1100 'z')
      logText = logRows 700 end
  print (length logText,drop (length logText - 3) logText,take 8 logText)
  print (length end,head end)
  -- A nonliteral left list can be shared and need not be finite.
  let append a b = a ++ b
  print (take 7 (append ring tailError),take 4 ring)
