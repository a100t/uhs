-- Specialize closed scalar loops before closure conversion. Only expressions
-- proven total on machine integers are admitted inside the loop. The outer
-- argument must be demanded even on the first (possibly empty) iteration.
module Uhs.Fusion (fuseLoops, treeRules) where

import Uhs.Core
import Uhs.Index
import Uhs.Type (Type(..), Scheme(..))

type Env = [(String,Expr)]
type Code = Either () String

-- A variable-only equation is a lambda with a trivial match in Core.
equations :: Expr -> [Clause]
equations = peel []
  where
    peel ns (Lam n body) = peel (n:ns) body
    peel ns (Match xs rows) | length xs == length ns && [v | Var v <- xs] == reverse ns = rows
    peel _ _ = []

locals :: [Bind] -> Env
locals bs = [(n,e) | Bind n e <- bs]

-- Catamorphism after an unfold: fold (leaf x) = x; fold (branch l r) =
-- fold l `op` fold r. Distribute the consumer through both producer rows.
-- The recursive result is ordinary Core, subject to the normal worker
-- demand check. Other clients can still observe the original tree.
treeRules :: Names Scheme -> CoreModule -> [(String,String,Bind)]
treeRules sigs (CoreModule bs cons) =
  [(build,fold,Bind name (Lam a (Lam b (Match [Var a,Var b]
     [Clause ps (Body base),Clause qs (Body (App (App (Var op) (recur name l x)) (recur name r y)))])))) |
    Bind fold f <- bs,
    [Clause [PCon leaf [PVar v]] (Body (Var w)),Clause [PCon branch [PVar p,PVar q]]
      (Body (App (App (Var op) (App (Var g) (Var u))) (App (Var h) (Var t))))] <- [equations f],
    v == w,g == fold,h == fold,p == u,q == t,op `elem` ["+","*","-"],lazy leaf,lazy branch,
    Just (Scheme [] (TFun ty (TCon "Int"))) <- [findName fold sigs],
    Bind build fun@(Lam a (Lam b _)) <- bs,
    Just (Scheme [] (TFun (TCon "Int") (TFun (TCon "Int") result))) <- [findName build sigs],ty == result,
    [Clause ps (Body (App (Var c) base)),Clause qs (Body (App (App (Var d)
       (App (App (Var k) l) x)) (App (App (Var j) r) y)))] <- [equations fun],
    c == leaf,d == branch,k == build,j == build,
    name <- ["\0fold:" ++ fold ++ ":" ++ build]]
  where
    recur name i z = App (App (Var name) i) z
    lazy n = or [all (==0) mask | ConInfo k _ _ mask <- cons,n == k]

-- Recognize the algebra, not a particular library function. The update
-- must be shared, forced, and used as the next accumulator in that order.
strictFold :: String -> Expr -> Bool
strictFold name e = case equations e of
  [Clause [p,PVar z,PCon "[]" []] (Body (Var r)),
   Clause [PVar f,PVar a,PCon ":" [PVar x,PVar xs]]
    (Body (Let [Bind v (App (App (Var g) (Var b)) (Var h))]
      (App (App (Var "seq") (Var w)) (App (App (App (Var k) (Var u)) (Var t)) (Var ys)))))] ->
    lazy p && z == r && f == g && a == b && x == h && v == w && k == name && f == u && v == t && xs == ys
  _ -> False
  where
    lazy (PVar _) = True
    lazy PWild = True
    lazy _ = False

-- Evaluate known local functions symbolically. Actuals are Core trees, never
-- unevaluated C fragments from the source. Bound expansion for recursive or
-- exponentially duplicating helpers and fall back to the ordinary backend.
scalar :: [(String,String)] -> Env -> Expr -> Code
scalar vars defs e = go 32 defs e []
  where
    go :: Int -> Env -> Expr -> [Expr] -> Code
    go 0 _ _ _ = Left ()
    go d env expr args = case (expr,args) of
      (Lit (LInt n),[]) -> Right ("((uint64_t)" ++ (if n == minBound then "INT64_MIN" else show n) ++ ")")
      (Let bs body,_) -> go (d-1) (locals bs ++ env) body args
      (App f x,_) -> go d env f (x:args)
      (Var ".",[f,g,x]) -> go (d-1) env f [App g x]
      (Var "seq",[Var x,Var y]) | x == y -> next (Var x)
      (Var "\0io:scalarAbs",[x]) -> do
        a <- next x
        pure ("uhs_abs_bits(" ++ a ++ ")")
      (Var "mod",[x,Lit (LInt m)]) | m > 0 -> do
        a <- next x
        pure ("uhs_mod_positive(" ++ a ++ "," ++ show m ++ ")")
      (Var op,[x,y]) | op `elem` ["+","-","*"] -> do
        a <- next x
        b <- next y
        pure ("(" ++ a ++ op ++ b ++ ")")
      (Var n,_) -> case lookup n env of
        Just rhs -> go (d-1) env rhs args
        Nothing | null args -> maybe (Left ()) Right (lookup n vars)
        _ -> Left ()
      (Lam _ _,_) -> case equations expr of
        [Clause ps (Body body)] ->
          let ns = [n | PVar n <- ps]
          in if length ns == length ps && length args >= length ns
             then go (d-1) (zip ns args ++ env) body (drop (length ns) args)
             else Left ()
        _ -> Left ()
      _ -> Left ()
      where
        next x = do
          code <- go (d-1) env x []
          if null (drop 4096 code) then Right code else Left ()

finish :: String -> String
finish x = "t[0] = uhs_mk_int(rt,uhs_bits_to_i64(" ++ x ++ ")); break;\n"

fuseLoops :: CoreModule -> Expr -> Maybe LExpr
fuseLoops (CoreModule binds _) = select
  where
    folds = [n | Bind n e <- binds,strictFold n e]
    select (Match [_] [Clause [PVar input] (Body body)]) =
      let (defs,call) = case body of { Let bs e -> (locals bs,e); _ -> ([],body) }
      in case plan input defs call of
        Right code | null (drop 4096 code) -> Just (LKernel [False] code)
        _ -> Nothing
    select _ = Nothing
    plan input defs expr = case expr of
      App (Var "length") (App (Var generator) (Var depth)) | input == depth ->
        prefixCount input defs generator
      App (App (App (Var fold) step) seed) (App (App (Var "enumFromTo") lo) (Var hi))
        | hi == input && fold `elem` folds -> do
          start <- scalar [] [] lo
          initial <- scalar [] [] seed
          update <- scalar [("\0acc","acc"),("\0item","i"),(input,"v0")] defs
                           (App (App step (Var "\0acc")) (Var "\0item"))
          pure ("uint64_t i=" ++ start ++ ", acc=" ++ initial ++ ";\n"
            ++ "if (uhs_bits_to_i64(i)<=uhs_bits_to_i64(v0)) for (;;) {\n"
            ++ "  acc=" ++ update ++ "; if (i==v0) break; ++i;\n}\n" ++ finish "acc")
      App (App (Var f) x) y -> case lookup f defs of
        Just loop -> localLoop input defs f x y (equations loop)
        _ -> Left ()
      _ -> Left ()

-- Count a prefix search without materializing its list of successful
-- paths. A generator extends a smaller path with each element of an Int
-- range. Its guard is a pure short-circuiting scan of the old path. The
-- stack stores just the chosen values, so space is linear in depth.
prefixCount :: String -> Env -> String -> Code
prefixCount input defs generator = case lookup generator defs of
  Just gen -> case equations gen of
    [Clause [PLit (LInt 0)] (Body (App (App (Var ":") (Var "[]")) (Var "[]"))),
     Clause [PVar k] (Body more)] -> do
      (xs,source,inner) <- generatorStep more
      (x,range,guarded) <- generatorStep inner
      case (source,range,guarded) of
        (App (Var rec) (App (App (Var "-") (Var n)) (Lit (LInt 1))),
         App (App (Var "enumFromTo") lo) (Var hi),
         Match [App (App (App (Var test) (Var a)) (Var b)) z]
           [Clause [PCon "True" []] (Body (App (App (Var ":") (App (App (Var ":") (Var h)) (Var t))) (Var "[]"))),
            Clause [PCon "False" []] (Body (Var "[]"))])
          | rec == generator && n == k && hi == input && [a,b,h,t] == [x,xs,x,xs] -> do
            first <- scalar [] [] lo
            initial <- scalar [] [] z
            condition <- scanPredicate defs test
            pure (searchCode first initial condition)
        _ -> Left ()
    _ -> Left ()
  _ -> Left ()
  where
    generatorStep (App (App (Var "concatMap") (Lam i (Match [Var j]
        [Clause [PVar x] (Body body),Clause [PWild] (Body (Var "[]"))]))) source)
      | i == j = Right (x,source,body)
    generatorStep _ = Left ()

scanPredicate :: Env -> String -> Code
scanPredicate defs test = case lookup test defs of
  Just fun -> case equations fun of
    [Clause [PWild,PCon "[]" [],PWild] (Body (Var "True")),
     Clause [PVar x,PCon ":" [PVar h,PVar t],PVar i] (Body body)] ->
       let term = scalar [(x,"x"),(h,"path[j-1]"),(i,"offset")] []
           walk (App (App (Var "&&") (App (App (Var op) a) b)) rest)
             | op `elem` ["==","/=","<",">","<=",">="] = do
               u <- term a
               v <- term b
               more <- walk rest
               let cmp = if op == "/=" then "!=" else op
               pure ("if (!(uhs_bits_to_i64(" ++ u ++ ")" ++ cmp ++ "uhs_bits_to_i64(" ++ v ++ "))) break;\n" ++ more)
           walk (App (App (App (Var g) (Var y)) (Var ys)) step)
             | g == test && x == y && t == ys = do
               next <- term step
               pure ("offset=" ++ next ++ ";\n")
           walk _ = Left ()
       in walk body
    _ -> Left ()
  _ -> Left ()

searchCode :: String -> String -> String -> String
searchCode first initial condition = unlines
  [ "uint64_t x=" ++ first ++ ", count=(v0==0); size_t depth=0;"
  , "if (v0 && uhs_bits_to_i64(v0)>=uhs_bits_to_i64(x)) {"
  , "  if (v0>SIZE_MAX/sizeof(uint64_t)) uhs_die(\"search depth overflow\");"
  , "  uint64_t *path=malloc((size_t)v0*sizeof *path);"
  , "  if (!path) uhs_die(\"out of memory (search stack)\");"
  , "  for (;;) {"
  , "    uint64_t offset=" ++ initial ++ "; size_t j=depth;"
  , "    for (;j;--j) {", condition, "    }"
  , "    if (!j) {"
  , "      if (depth+1==v0) ++count;"
  , "      else { path[depth++]=x; x=" ++ first ++ "; continue; }"
  , "    }"
  , "    while (x==v0 && depth) x=path[--depth];"
  , "    if (x==v0) break; ++x;"
  , "  }", "  free(path);", "}", finish "count" ]

-- Both the counter and accumulator stay in registers. Calculate both new
-- values before assigning either: the step may depend on the old counter.
localLoop :: String -> Env -> String -> Expr -> Expr -> [Clause] -> Code
localLoop input defs f start seed rows = case rows of
  [Clause [PVar i,PVar a] (Guards [(App (App (Var op) (Var j)) (Var limit),Var result),
    (Var otherwiseName,next)])] | i == j && limit == input && result == a &&
      op `elem` ["<",">","<=",">=","=="] && otherwiseName `elem` ["otherwise","True"] ->
        loop i a ("uhs_bits_to_i64(i)" ++ op ++ "uhs_bits_to_i64(v0)") next
  [Clause [PLit (LInt 0),PVar z] (Body (Var r)),Clause [PVar i,PVar a] (Body next)]
    | z == r -> case start of
        Var n | n == input -> loop i a "i==0" next
        _ -> Left ()
  _ -> Left ()
  where
    loop i a stop next = do
      let (env,call) = case next of
            Let [Bind n rhs] (App (App (Var "seq") (Var k)) e@(App _ (Var v)))
              | n == k && n == v -> ((n,rhs):defs,e)
            _ -> (defs,next)
          value = scalar [(i,"i"),(a,"acc"),(input,"v0")] env
      x <- scalar [(input,"v0")] [] start
      y <- scalar [] [] seed
      case call of
        App (App (Var g) u) v | f == g -> do
          j <- value u
          b <- value v
          pure ("uint64_t i=" ++ x ++ ", acc=" ++ y ++ ";\nwhile (!(" ++ stop ++ ")) {\n"
             ++ "  uint64_t next=" ++ j ++ "; acc=" ++ b ++ "; i=next;\n}\n" ++ finish "acc")
        _ -> Left ()
