module TypesProbe where
import Common.Name
import Common.Syntax
import Common.Unique
import Common.IdNice
import Kind.Kind
import Lib.PPrint (asString,pretty)
import Type.Type
import Type.TypeVar
import Type.Pretty (defaultEnv,niceType)

main = do
  let (tv,next) = runUnique 21 (freshTypeVar kindStar Meta)
      a = TVar tv
      tp = typeFun [(newName "x",a)] typeTotal (typeApp typeList [a])
      sub = subSingle tv typeInt
      replaced = sub |-> tp
  print (next,tvsMember tv (ftv tp),tvsIsEmpty (ftv replaced))
  print (eqType (sub |-> a) typeInt)
  putStrLn (asString (niceType defaultEnv replaced))
  putStrLn (asString (pretty typeBool))
  putStrLn (niceShow (niceExtend [1,2,3] ["first","second","third"] niceEmpty) 2)
  putStrLn (show (Fip (AllocAtMost 3 <> AllocAtMost 7)))
