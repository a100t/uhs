module ConstructorSections where
import qualified Data.Set as S
import qualified Data.Map as M
import qualified Data.IntMap as I

data Entry = Entry Int String deriving Show
main = do
  print ((`Entry` "x") 4)
  print ((2 `Entry`) "y")
  print (3 `Entry` "z")
  let s = S.fromList [1,2,3::Int] S.\\ S.singleton 2
      m = M.fromSet (*3) s
  print (M.toList (m M.\\ M.singleton 3 undefined))
  print (S.toList (M.keysSet m))
  print (I.toList (I.intersectionWith (+) (I.fromList [(2,4::Int),(1,5)]) (I.singleton 1 9)))
