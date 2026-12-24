-- Specialize closed scalar loops before closure conversion. Only expressions
-- proven total on machine integers are admitted inside the loop. The outer
-- argument must be demanded even on the first (possibly empty) iteration.
module Uhs.Fusion (fuseLoops, treeRules, rangeMap, listReducer, rangeUse, strictFold, producerFold) where

import Uhs.Core
import Uhs.Index
import Uhs.Type (Type(..), Scheme(..))
import Uhs.Worker (streamWorker)
import Uhs.Static (fits)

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

-- Derive a fold algebra from all constructor equations. Distribute it
-- through the producer's cases. The result is ordinary Core, subject to
-- the usual worker demand check. Other clients still see the original tree.
treeRules :: Names Scheme -> CoreModule -> [(String,String,Bind)]
treeRules sigs (CoreModule bs cons) =
  [(build,fold,Bind name (Lam a (Lam b (Match [Var a,Var b] rows)))) |
    Bind fold f <- bs,
    clauses@(_:_:_) <- [equations f],Right algebra <- [mapM (reducer fold) clauses],
    Just (Scheme [] (TFun ty (TCon "Int"))) <- [findName fold sigs],
    Bind build fun@(Lam a (Lam b _)) <- bs,
    Just (Scheme [] (TFun (TCon "Int") (TFun (TCon "Int") result))) <- [findName build sigs],ty == result,
    name <- ["\0fold:" ++ fold ++ ":" ++ build],producer@(_:_) <- [equations fun],
    Right rows <- [mapM (rewrite build name algebra []) producer]]
  where
    reducer _ (Clause [PCon c [PVar x]] (Body (Var y))) | x == y = Right (c,"")
    reducer f (Clause [PCon c [PVar x,PVar y]] (Body rhs)) = case strictResult rhs of
      App (App (Var op) (App (Var g) (Var u))) (App (Var h) (Var v))
        | f == g && f == h && x == u && y == v && lazy c && op `elem` ["+","-","*"] -> Right (c,op)
      _ -> Left ()
    reducer _ _ = Left ()
    rewrite f name algebra env (Clause ps (Body rhs)) = do
      body <- distribute env rhs
      pure (Clause ps (Body body))
      where
        distribute scope (Match tests rows) = fmap (Match tests) (mapM (rewrite f name algebra scope) rows)
        distribute scope (Let defs body) = do
          -- Keep the original lazy bindings if any test or field needs
          -- them. Drop dead producers only after all paths are rewritten.
          out <- distribute (locals defs ++ scope) body
          let names = map fst (locals defs)
          pure (if any (\n -> n `elem` freeVarsExpr out) names then Let defs out else out)
        distribute _ (App (Var c) value) | lookup c algebra == Just "" = Right value
        distribute scope (App (App (Var c) l) r) = case lookup c algebra of
          Just op | op /= "" -> do
            x <- child scope l
            y <- child scope r
            pure (App (App (Var op) x) y)
          _ -> Left ()
        distribute _ _ = Left ()
        child scope (Var v) = maybe (Left ()) recur (lookup v scope)
        child _ e = recur e
        recur (App (App (Var g) a) b) | f == g = Right (App (App (Var name) a) b)
        recur _ = Left ()
    rewrite _ _ _ _ _ = Left ()
    lazy n = or [all (==0) mask | ConInfo k _ _ mask <- cons,n == k]
    -- A sequencing chain can be removed here only if the final strict
    -- operation consumes each result once, in the same order.
    strictResult (Let bs (App (App (Var "seq") (Var a)) (App (App (Var "seq") (Var b))
        (App (App (Var op) (Var x)) (Var y))))) | a == x && b == y && a /= b && length bs == 2 =
      App (App (Var op) (get a)) (get b)
      where get n = maybe (Var n) id (lookup n (locals bs))
    strictResult e = e

-- Return the step, seed and list positions. The empty case must return
-- the seed unchanged. Each update must be shared, forced and then passed
-- to the recursive call, preserving the function and advancing one cell.
strictFold :: String -> Expr -> Maybe (Int,Int,Int)
strictFold name e = case rows of
  [Clause nil (Body (Var r)),Clause cons
    (Body (Let [Bind v (App (App (Var g) (Var b)) (Var h))]
      (App (App (Var "seq") (Var w)) (App (App (App (Var k) (Var u)) (Var t)) (Var ys)))))]
      | name == k && v == w && length nil == 3 && length cons == 3 ->
        let args = zip [0..] (zip (zip nil cons) [u,t,ys])
        in case ([i | (i,((p,PVar f),x)) <- args,lazy p,f == g,x == f],
                 [i | (i,((PVar z,PVar a),x)) <- args,z == r,a == b,x == v],
                 [i | (i,((PCon "[]" [],PCon ":" [PVar y,PVar xs]),x)) <- args,y == h,x == xs]) of
          ([i],[j],[l]) | i /= j -> Just (i,j,l)
          _ -> Nothing
  _ -> Nothing
  where
    rows = case equations e of
      [Clause ps (Body (Match [Var list] cs))] | all lazy ps, list `elem` [n | PVar n <- ps],
        length cs == 2 -> [Clause (map (replace list p) ps) rhs | Clause [p] rhs <- cs]
      cs -> cs
    replace list p (PVar n) | n == list = p
    replace _ _ q = q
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
        _ -> case (expr,args) of
          (Lam n body,x:xs) -> go (d-1) ((n,x):env) body xs
          _ -> Left ()
      _ -> Left ()
      where
        next x = do
          code <- go (d-1) env x []
          if null (drop 4096 code) then Right code else Left ()

finish :: String -> String
finish x = "t[0] = uhs_mk_int(rt,uhs_bits_to_i64(" ++ x ++ ")); break;\n"

-- Multiple consumers can share the two delayed endpoints instead of the
-- entire spine. Only open maps built from total, strict Int operations.
-- In particular a constant map doesn't establish that the input is Int.
strictInt :: [String] -> Expr -> Maybe [String]
strictInt names (Var n) | n `elem` names = Just [n]
strictInt _ (Lit (LInt _)) = Just []
strictInt ns (App (App (Var op) a) (Lit (LInt d)))
  | d > 0 && op `elem` ["div","mod","quot","rem"] = strictInt ns a
strictInt ns (App (App (Var op) a) b) | op `elem` ["+","-","*"] = do
  x <- strictInt ns a
  y <- strictInt ns b
  pure (x ++ y)
strictInt _ _ = Nothing

rangeMap :: Expr -> Maybe (Expr,Expr,String)
rangeMap (App (App (Var "map") f) (App (App (Var "enumFromTo") lo) hi)) = case f of
  Lam n (Match [Var m] [Clause [PVar x] (Body e)]) | n == m -> check x e
  Lam n e -> check n e
  _ -> Nothing
  where
    check x e@(App _ _) = case (strictInt [x] e,scalar [(x,"i")] [] e) of
      (Just (_:_),Right code) | null (drop 256 code) -> Just (lo,hi,code)
      _ -> Nothing
    check _ _ = Nothing
rangeMap _ = Nothing

listReducer :: Bind -> [(String,String)]
listReducer (Bind f fun) = case equations fun of
  [Clause [PCon "[]" [],PVar z] (Body (Var r)),Clause [PCon ":" [PVar h,PVar t],PVar a]
    (Body (Let [Bind k rhs] (App (App (Var "seq") (Var v)) (App (App (Var g) (Var xs)) (Var u)))))]
      | z == r && k == v && k == u && f == g && xs == t ->
          case (strictInt [a,h] rhs,scalar [(a,"acc"),(h,"item")] [] rhs) of
            (Just ns,Right code) | a `elem` ns && h `elem` ns && null (drop 512 code) -> [(f,code)]
            _ -> []
  _ -> []

-- First two slots are forced only on demand. The subtraction is unsigned
-- and done after comparing signed bounds, including the 2^64-element case.
rangeUse :: (Expr,Expr,String) -> Int -> String -> [Expr] -> Expr
rangeUse (lo,hi,mapper) skip op args = RunKernel (lo:hi:args) (LKernel [(i,False) | i <- [0..1+length args]] code)
  where
    start = "uint64_t i=v0,skip=" ++ show skip ++ ";\n"
    empty = "uhs_bits_to_i64(i)>uhs_bits_to_i64(v1) || v1-i<skip"
    code = case args of
      [] -> start ++ "if (" ++ empty ++ ") uhs_die(\"" ++ op ++ ": empty list\");\n"
            ++ (if op == "head" then "i+=skip;\n" else "i=v1;\n") ++ finish mapper
      _ -> start ++ "uint64_t acc=v2;\nif (!(" ++ empty ++ ")) { i+=skip; for (;;) {\n"
            ++ "uint64_t item=" ++ mapper ++ "; acc=" ++ op ++ "; if (i==v1) break; ++i;\n}}\n" ++ finish "acc"

-- Compile a pipeline to one scalar loop. Accumulate the stages backwards
-- from the consumer, then feed each element through them in source order.
-- A filter skips later stages, not the final range bound check.
data Stage = MapStep Expr | FilterStep Expr

-- Turn a directly consumed unfold into ordinary worker input. A nil exits,
-- a bare recursive call skips, and a cons updates the accumulator before
-- advancing. The worker checker rejects effects, partial operations, free
-- variables and recursive calls other than tail transfers. The producer's
-- original entry remains available to shared or escaping uses.
producerFold :: Names Scheme -> [Bind] -> (Expr -> [Expr] -> Maybe Expr) -> Expr -> Expr -> Expr -> Maybe Expr
producerFold types bs expand = fuse
  where
    sources = indexNames [(n,(ps,body)) | Bind n rhs@(Lam _ _) <- bs,
      Just (Scheme [] ty) <- [findName n types],(ps,body) <- [lambdaSpine rhs],
      length ps <= 6,ty == foldr (\_ -> TFun int) (TList int) ps,fits 96 body]
    int = TCon "Int"
    acc = "\0streamAcc"
    loop = "\0streamLoop"
    item i = "\0streamItem" ++ show i
    fuse f seed@(Lit (LInt _)) xs = stages f seed [] xs
    fuse _ _ _ = Nothing
    stages step seed ops (App (App (Var op) f) xs) | op == "map" || op == "filter" =
      if length ops >= 4 then Nothing else
        stages step seed ((if op == "map" then MapStep f else FilterStep f):ops) xs
    stages step seed ops xs = do
      (name,actual) <- spine xs []
      (ps,body) <- findName name sources
      (maps,update) <- process step 0 ops
      let params = ps ++ [acc]
          row (Clause pats r) = fmap (Clause (pats ++ [PVar acc])) (right r)
          right (Body e) = fmap Body (out e)
          right (Guards gs) = fmap Guards (mapM (\(g,e) -> fmap ((,) g) (out e)) gs)
          right _ = Nothing
          out (Var "[]") = Just (Var acc)
          out (Let defs e) = fmap (Let defs) (out e)
          out (Match [g] [Clause [PCon "True" []] (Body a),Clause [PCon "False" []] (Body b)]) = do
            t <- out a
            f <- out b
            pure (branch g t f)
          out (App (App (Var ":") h) rest) = do
            next <- advance rest update
            pure (foldr bindItem next ((item 0,h):maps))
          out e = advance e (Var acc)
          advance (Var "[]") a = Just a
          advance e a = case spine e [] of
            Just (g,ys) | g == name && length ys == length ps -> Just (foldl App (Var loop) (ys ++ [a]))
            _ -> Nothing
      case body of
        Match vars rows | length actual == length ps && length vars == length ps && [v | Var v <- vars] == ps -> do
          cs <- mapM row rows
          let fused = Match (map Var params) cs
          if fits 256 fused then streamWorker loop params (actual ++ [seed]) fused else Nothing
        _ -> Nothing
    spine (App f x) args = spine f (x:args)
    spine (Var n) args = Just (n,args)
    spine _ _ = Nothing
    branch g t f = Match [g] [Clause [PCon "True" []] (Body t),Clause [PCon "False" []] (Body f)]
    bindItem (n,x) e = Let [Bind n x] (App (App (Var "seq") (Var n)) e)
    -- Each map gets a fresh slot, so multiple uses share one computation.
    -- Only total arithmetic may move before a filter. Rejection preserves
    -- the accumulator and does not duplicate the producer's transition.
    process step i [] = do
      update <- expand step [Var acc,Var (item i)]
      used <- strictInt [acc,item i] update
      if acc `elem` used && item i `elem` used then Just ([],update) else Nothing
    process step i (FilterStep f:rest) = do
      g <- expand f [Var (item i)]
      (bs,next) <- process step i rest
      pure (bs,branch g next (Var acc))
    process step i (MapStep f:rest) = do
      x <- expand f [Var (item i)]
      _ <- strictInt [item i] x
      (bs,next) <- process step (i+1) rest
      pure ((item (i+1),x):bs,next)

stream :: String -> Env -> Expr -> Code
stream arg env expression = case expression of
  App (App (App (Var "foldr") (Var op)) seed) xs | op == "+" || op == "*" -> do
    initial <- scalar [] [] seed
    collect op initial [] xs
  App (Var "length") xs -> collect "count" "0" [] xs
  _ -> Left ()
  where
    collect op init stages (App (App (Var "map") f) xs) = collect op init (MapStep f:stages) xs
    collect op init stages (App (App (Var "filter") f) xs) = collect op init (FilterStep f:stages) xs
    collect op init stages (App (App (Var "enumFromTo") a) b) | bound a || bound b = do
      lo <- scalar vars env a
      hi <- scalar vars env b
      step <- pipeline op stages 0
      pure ("uint64_t i=" ++ lo ++ ",end=" ++ hi ++ ",acc=" ++ init ++ ";\n"
        ++ "if (uhs_bits_to_i64(i)<=uhs_bits_to_i64(end)) for (;;) {\nuint64_t item0=i;\n"
        ++ step ++ "if (i==end) break; ++i;\n}\n" ++ finish "acc")
    collect _ _ _ _ = Left ()
    vars = [(arg,"v0")]
    bound (Var n) = n == arg
    bound _ = False
    item i = "item" ++ show i
    pipeline :: String -> [Stage] -> Int -> Code
    pipeline "count" [] _ = Right "++acc;\n"
    pipeline op [] i = Right ("acc " ++ op ++ "= " ++ item i ++ ";\n")
    pipeline op (MapStep f:rest) i = do
      x <- scalar (("\0input",item i):vars) env (App f (Var "\0input"))
      tail <- pipeline op rest (i+1)
      pure ("uint64_t " ++ item (i+1) ++ "=" ++ x ++ ";\n" ++ tail)
    pipeline op (FilterStep f:rest) i = do
      p <- predicate i f
      tail <- pipeline op rest i
      pure ("if (" ++ p ++ ") {\n" ++ tail ++ "}\n")
    predicate i (Lam n (Match [Var v] [Clause [PVar p] (Body e)])) | n == v = predicate i (Lam p e)
    predicate i (Lam n (App (App (Var cmp) a) b)) | cmp `elem` ["==","/=","<","<=",">",">="] = do
      let term = scalar ((n,item i):vars) env
      x <- term a
      y <- term b
      pure ("uhs_bits_to_i64(" ++ x ++ ")" ++ (if cmp == "/=" then "!=" else cmp) ++ "uhs_bits_to_i64(" ++ y ++ ")")
    predicate _ _ = Left ()

fuseLoops :: CoreModule -> Expr -> Maybe LExpr
fuseLoops (CoreModule binds _) = select
  where
    folds = [n | Bind n e <- binds,strictFold n e == Just (0,1,2)]
    select (Match [_] [Clause [PVar input] (Body body)]) =
      let (defs,call) = case body of { Let bs e -> (locals bs,e); _ -> ([],body) }
      in case plan input defs call of
        Right code | null (drop 4096 code) -> Just (LKernel [(0,False)] code)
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
      _ -> stream input defs expr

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
      case (source,inner) of
        (App (Var rec) (App (App (Var "-") (Var n)) (Lit (LInt 1))),
         App (App (Var "map") (Lam x (App (App (Var ":") (Var h)) (Var t))))
          (App (App (Var "filter") (Lam p (App (App (App (Var test) (Var a)) (Var b)) z)))
           (App (App (Var "enumFromTo") lo) (Var hi))))
          | rec == generator && n == k && hi == input && [a,b,h,t] == [p,xs,x,xs] -> do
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
