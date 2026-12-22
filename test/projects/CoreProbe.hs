module CoreProbe where
import Core.Core
import Common.Name
import Type.Type

increment (Lit (LitInt n)) = Lit (LitInt (n+1))
increment e = e

collect (Lit (LitInt n)) ns = n:ns
collect _ ns = ns

main = do
  let a = TName (newName "apple") typeInt
      b = TName (newName "banana") typeInt
      names = tnamesFromList [a,b,a]
      expr = App (Lit (LitInt 3)) [Lit (LitInt 4),Lit (LitInt 7)]
  print (tnamesMember a names,tnamesDisjoint names tnamesEmpty,tnamesDisjoint names names)
  print (foldExpr collect [] (rewriteBottomUp increment expr))
  rewritten <- rewriteTopDownM (return . increment) expr
  print (foldExpr collect [] rewritten)
  print (anySubExpr (\e -> case e of { Lit (LitInt n) -> n == 8; _ -> False }) rewritten)
