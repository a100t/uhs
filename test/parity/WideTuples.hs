module WideTuples where
import Modules.Combine (Combine((<+>)),Value(..))
import qualified Data.IntSet as S

main = do
  let t = (1::Int,False,True,"",[""],(),(),"",'a',"",[]::[Int])
  print (t,"",[t])
  let (x,_,_,_,_,_,_,_,_,_,ys) = t
      Value y = Value x <+> Value 4
  print (S.toList (S.unions [S.fromList (y:x:ys),S.singleton (-2)]))
