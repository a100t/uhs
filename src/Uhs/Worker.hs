-- Demand-checked lowering of closed, first-order integer functions.
module Uhs.Worker (selectWorker, selectExact, affineLoop, quadratic) where

import Uhs.Core

-- The graph has already checked the complete Int signature and arity.
selectWorker :: String -> [String] -> Expr -> Maybe IntBody
selectWorker name params expr = case workerBody name params expr of
  Right body | all (demanded body) [1..length params] -> Just body
  _ -> Nothing

-- Reuse the demand proof for Integer. Only tail calls are admissible here:
-- a failing machine operation restarts the pure, boxed implementation.
selectExact :: String -> [String] -> Expr -> Maybe IntBody
selectExact name params expr = case selectWorker name params (lower expr) of
  Just body | valid body -> Just body
  _ -> Nothing
  where
    lower (Var n) = Var (maybe n id (lookup n operations))
    lower (App f x) = App (lower f) (lower x)
    lower (Let bs x) = Let [Bind n (lower rhs) | Bind n rhs <- bs] (lower x)
    lower (Match xs cs) = Match (map lower xs) (map clause cs)
    lower e = e
    clause (Clause ps (Body x)) = Clause ps (Body (lower x))
    clause (Clause ps (Guards gs)) = Clause ps (Guards [(lower a,lower b) | (a,b) <- gs])
    clause c = c
    operations = [("\0io:integerAdd","+"),("\0io:integerSub","-"),("\0io:integerMul","*"),("\0io:integerMod","mod")]
    simple (KCall _) = False
    simple (KSelect _ _ _ _ _) = False
    simple (KBin op a b) = op `elem` ["+","-","*","mod"] && simple a && simple b
    simple _ = True
    valid (KReturn (KCall args)) = all simple args
    valid (KReturn v) = simple v
    valid (KLet _ v body) = simple v && valid body
    valid (KIf _ a b t f) = simple a && simple b && valid t && valid f

-- A parameter may be unboxed only if every returning path demands it.
-- The recursive case is induction on finite evaluations: each completed
-- recursive call has a smaller evaluation tree and needs all its arguments.
-- Calls to other functions and partial operations are outside this fragment.
demanded :: IntBody -> Int -> Bool
demanded body i = case body of
  KReturn value -> uses value
  KLet _ value next -> uses value || demanded next i
  KIf _ a b yes no -> uses a || uses b || (demanded yes i && demanded no i)
  where
    uses term = case term of
      KSlot j -> i == j
      KLit _ -> False
      KBin _ a b -> uses a || uses b
      KCall args -> any uses args
      KSelect _ a b t f -> uses a || uses b || (uses t && uses f)

workerBody :: String -> [String] -> Expr -> Either () IntBody
workerBody self params (Match scruts clauses) = do
  args <- mapM scrutinee scruts
  if args == params then equations clauses else Left ()
  where
    arity = length params
    scrutinee (Var n) = Right n
    scrutinee _ = Left ()
    -- Keep one environment slot per argument, including wildcards. One
    -- literal test per row keeps the ordered decision tree linear in size.
    parameter (PVar n,_) = Right (n,[])
    parameter (PWild,_) = Right ("",[])
    parameter (PLit (LInt n),i) = Right ("",[(i,n)])
    parameter _ = Left ()
    equations [] = Left ()
    equations (Clause ps rhs:rest) = do
      fields <- mapM parameter (zip ps [1..])
      let env = zip (map fst fields) [1..]
          lower = lowerBody self arity env
      if length ps /= arity then Left () else case (concatMap snd fields,rhs) of
        ([],Body e) -> lower e
        ([(i,n)],Body e) -> do
          yes <- lower e
          no <- equations rest
          pure (KIf "==" (KSlot i) (KLit n) yes no)
        ([],Guards gs) -> guarded env gs (equations rest)
        _ -> Left ()
    guarded _ [] fallback = fallback
    guarded env ((g,e):gs) fallback = case g of
      Var name | name == "otherwise" || name == "True" -> lowerBody self arity env e
      _ -> lowerTest self arity env g (lowerBody self arity env e) (guarded env gs fallback)
workerBody _ _ _ = Left ()

lowerTest :: String -> Int -> [(String,Int)] -> Expr -> Either () IntBody -> Either () IntBody -> Either () IntBody
lowerTest self arity env (App (App (Var op) a) b) yes no
  | op `elem` ["==","/=","<","<=",">",">="] = do
    x <- lowerTerm self arity env a
    y <- lowerTerm self arity env b
    t <- yes
    f <- no
    pure (KIf op x y t f)
lowerTest _ _ _ _ _ _ = Left ()

lowerBody :: String -> Int -> [(String,Int)] -> Expr -> Either () IntBody
lowerBody self arity env expr = case expr of
  Match [g] [Clause [PCon "True" []] (Body yes),Clause [PCon "False" []] (Body no)] ->
    lowerTest self arity env g (lowerBody self arity env yes) (lowerBody self arity env no)
  -- Follow seq order, even within a group. The term checker sees only
  -- preceding slots, so cycles and dependencies on later values fail.
  Let bs (App (App (Var "seq") (Var n)) next)
    | Just rhs <- lookup n [(v,e) | Bind v e <- bs] -> do
    value <- lowerTerm self arity env rhs
    let slot = length env + 1
        rest = [b | b@(Bind v _) <- bs,v /= n]
    body <- lowerBody self arity ((n,slot):env) (if null rest then next else Let rest next)
    pure (KLet slot value body)
  _ -> fmap KReturn (lowerTerm self arity env expr)

lowerTerm :: String -> Int -> [(String,Int)] -> Expr -> Either () IntTerm
lowerTerm self arity env = term
  where
    term (Lit (LInt n)) = Right (KLit n)
    term (Var name) = case lookup name env of
      Just i -> Right (KSlot i)
      Nothing -> Left ()
    term (App (App (Var op) x) (Lit (LInt d))) | op `elem` ["div","mod","quot","rem"] && d > 0 = do
      a <- term x
      pure (KBin op a (KLit d))
    term (App (App (Var op) a) b) | op `elem` ["+","-","*"] = do
      x <- term a
      y <- term b
      pure (KBin op x y)
    -- A C conditional can keep both alternatives lazy only when neither
    -- needs statement-level code (in particular, a recursive continuation).
    term (Match [g] [Clause [PCon "True" []] (Body a),Clause [PCon "False" []] (Body b)]) = do
      choice <- lowerTest self arity env g (fmap KReturn (term a)) (fmap KReturn (term b))
      case choice of
        KIf op x y (KReturn t) (KReturn f) | all simple [x,y,t,f] -> Right (KSelect op x y t f)
        _ -> Left ()
    term e = call e []
    simple (KCall _) = False
    simple (KBin _ a b) = simple a && simple b
    simple _ = True
    call (App f a) args = call f (a:args)
    call (Var name) args | name == self && length args == arity = fmap KCall (mapM term args)
    call _ _ = Left ()

-- An unboxed loop with a unit-stride counter and an affine accumulator
-- can jump over powers of two iterations. Match the *checked* worker, so
-- no laziness, exceptions or dictionary effects can be lost. All operations
-- on the coefficients have the same wrapping Int semantics as the loop.
type Coefficients = (Int,Int,Int) -- a*y + b*x + c

affineLoop :: IntBody -> Maybe LExpr
affineLoop (KIf cmp (KSlot i) (KLit end) (KReturn (KSlot s)) step)
  | (i,s) == (1,2) || (i,s) == (2,1) =
    case transition [(i,(0,1,0)),(s,(1,0,0))] step of
      Right ((0,1,d),(k,j,b)) | (cmp == "<=" && d == -1) || (cmp == ">=" && d == 1) ->
        let x = if i == 1 then "v0" else "v1"
            y = if s == 1 then "v0" else "v1"
            distance = if d == 1 then "end-" ++ x else x ++ "-end"
            bits n = if n == minBound then "((uint64_t)INT64_MIN)" else "((uint64_t)" ++ show n ++ ")"
            args = concatMap (\n -> "," ++ bits n) [d,k,j,b]
            code = "uint64_t end=" ++ bits end ++ ";\nif (!(uhs_bits_to_i64(" ++ x ++ ")" ++ cmp ++ "uhs_bits_to_i64(end)))\n"
              ++ "  " ++ y ++ "=uhs_advance(" ++ distance ++ "," ++ x ++ "," ++ y ++ args ++ ");\n"
              ++ "t[0]=uhs_mk_int(rt,uhs_bits_to_i64(" ++ y ++ ")); break;\n"
        in Just (LKernel [False,False] code)
      _ -> Nothing
  where
    linear = coefficients False
    transition env (KLet n e rest) = do
      value <- linear env e
      transition ((n,value):env) rest
    transition env (KReturn (KCall [a,b])) = do
      x <- linear env a
      y <- linear env b
      pure (if i == 1 then (x,y) else (y,x))
    transition _ _ = Left ()
affineLoop _ = Nothing

-- In a unary map, y can instead stand for x*x. Terms of higher degree,
-- calls and control flow keep the ordinary scalar worker.
quadratic :: IntBody -> Maybe Coefficients
quadratic (KReturn term) = case coefficients True [(1,(0,1,0))] term of
  Right abc -> Just abc
  Left _ -> Nothing
quadratic _ = Nothing

coefficients :: Bool -> [(Int,Coefficients)] -> IntTerm -> Either () Coefficients
coefficients _ env (KSlot n) = maybe (Left ()) Right (lookup n env)
coefficients _ _ (KLit x) = Right (0,0,x)
coefficients square env (KBin op a b) = do
  (x,y,z) <- coefficients square env a
  (u,v,w) <- coefficients square env b
  case op of
    "+" -> Right (x+u,y+v,z+w)
    "-" -> Right (x-u,y-v,z-w)
    "*" | x == 0 && y == 0 -> Right (z*u,z*v,z*w)
        | u == 0 && v == 0 -> Right (w*x,w*y,w*z)
        | square && x == 0 && u == 0 -> Right (y*v,y*w+z*v,z*w)
    _ -> Left ()
coefficients _ _ _ = Left ()
