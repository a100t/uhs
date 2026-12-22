-- Lower explicitly strict, monomorphic numeric loops. The accepted terms
-- are total scalar operations on already demanded arguments. In particular
-- there is no substitution of a general Haskell expression into C text.
module Uhs.Kernel (kernelPlans) where

import Uhs.Ast
import Uhs.Index
import Uhs.Type

-- True is Double; False is the unsigned bit representation of an Int.
type Scalars = [(String,(Bool,String))]
type Plan = ([Bool],String)

kernelPlans :: Names Scheme -> [HsDecl] -> Names Plan
kernelPlans types ds = indexNames (concatMap plan ds)
  where
    plan (HsFunBind _ [HsMatch _ f pats rhs]) | not (null pats) && all strict pats =
      case findName f types of
        Just (Scheme [] ty) -> case kernel f [n | PBang _ (PVar _ n) <- pats] ty rhs of
          Right body -> [(f,body)]
          Left _ -> []
        _ -> []
    plan _ = []
    strict (PBang _ (PVar _ _)) = True
    strict _ = False

kernel :: String -> [String] -> Type -> HsRhs -> Either () Plan
kernel f params ty rhs = do
  (kinds,result) <- signature ty
  if length kinds /= length params then Left () else pure ()
  let env = [(n,(d,"v" ++ show i)) | (i,(n,d)) <- zip [0..] (zip params kinds)]
      branch = action f kinds result
  case rhs of
    HsTrialRhs _ _ _ -> Left ()
    HsGuardRhs _ gs locals -> do
      scope <- bindings env locals
      code <- alternatives scope branch gs
      pure (kinds,code)
    HsUnRhs e locals -> do
      scope <- bindings env locals
      code <- branch scope e
      pure (kinds,code)
  where
    signature (TFun a b) = do
      d <- scalar a
      (args,r) <- signature b
      pure (d:args,r)
    signature t = do
      r <- scalar t
      pure ([],r)
    scalar (TCon "Double") = Right True
    scalar (TCon "Int") = Right False
    scalar _ = Left ()

bindings :: Scalars -> [HsDecl] -> Either () Scalars
bindings env [] = Right env
bindings env (HsPatBind _ pat (HsUnRhs e []):rest) = do
  more <- case (pat,e) of
    (PTuple _ ps,HsTuple _ es) -> mapM bind (zip ps es)
    _ -> fmap (\x -> [x]) (bind (pat,e))
  bindings (more ++ env) rest
  where
    bind (PBang _ p,x) = bind (p,x)
    bind (PVar _ n,x) = do
      value <- scalarTerm env x
      pure (n,value)
    bind _ = Left ()
bindings _ _ = Left ()

scalarTerm :: Scalars -> HsExpr -> Either () (Bool,String)
scalarTerm env expr = case expr of
  HsVar _ [n] -> maybe (Left ()) Right (lookup n env)
  HsIntLit _ i | i >= 0 -> Right (False,"((uint64_t)" ++ show i ++ ")")
  HsFloatLit _ text -> Right (True,"((double)(" ++ text ++ "))")
  HsInfixApp _ a [op] b | op `elem` ["+","-","*","num+","num-","num*","/"] -> do
    (da,x) <- scalarTerm env a
    (db,y) <- scalarTerm env b
    let symbol = if take 3 op == "num" then drop 3 op else op
    if da /= db || (not da && symbol == "/") then Left ()
      else Right (da,"(" ++ x ++ " " ++ symbol ++ " " ++ y ++ ")")
  _ -> Left ()

predicate :: Scalars -> HsExpr -> Either () String
predicate env (HsInfixApp _ a [op] b) | op `elem` ["==","/=","<",">","<=",">="] = do
  (da,x) <- scalarTerm env a
  (db,y) <- scalarTerm env b
  let signed t = if da then t else "uhs_bits_to_i64(" ++ t ++ ")"
      cmp = if op == "/=" then "!=" else op
  if da == db then Right (signed x ++ " " ++ cmp ++ " " ++ signed y) else Left ()
predicate _ _ = Left ()

alternatives :: Scalars -> (Scalars -> HsExpr -> Either () String) -> [(s,HsExpr,HsExpr)] -> Either () String
alternatives env branch [(_,HsVar _ [n],e)] | n == "otherwise" || n == "True" = branch env e
alternatives env branch ((_,g,e):gs) = do
  test <- predicate env g
  body <- branch env e
  more <- alternatives env branch gs
  pure ("if (" ++ test ++ ") {\n" ++ body ++ "}\n" ++ more)
alternatives _ _ _ = Left ()

action :: String -> [Bool] -> Bool -> Scalars -> HsExpr -> Either () String
action f kinds result env e = case e of
  HsIf _ cond yes no -> do
    test <- predicate env cond
    a <- action f kinds result env yes
    b <- action f kinds result env no
    pure ("if (" ++ test ++ ") {\n" ++ a ++ "}\n" ++ b)
  HsApp _ _ _ -> jump e []
  _ -> do
    (d,x) <- scalarTerm env e
    let box = if d then "uhs_mk_double(rt," ++ x ++ ")" else "uhs_mk_int(rt,uhs_bits_to_i64(" ++ x ++ "))"
    if d == result then pure ("t[0] = " ++ box ++ "; break;\n") else Left ()
  where
    jump (HsApp _ fn a) args = jump fn (a:args)
    jump (HsVar _ [n]) args | f == n = do
      parts <- mapM (scalarTerm env) args
      let numbered = zip [0..] parts
          decl d = if d then "double " else "uint64_t "
          store = concat [decl d ++ "n" ++ show i ++ " = " ++ x ++ ";\n" | (i,(d,x)) <- numbered]
          move = concat ["v" ++ show i ++ " = n" ++ show i ++ ";\n" | (i,_) <- numbered]
      if map fst parts == kinds then pure (store ++ move ++ "continue;\n") else Left ()
    jump _ _ = Left ()
