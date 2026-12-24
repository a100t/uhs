-- Demand-checked lowering of closed, first-order integer functions.
module Uhs.Worker (selectWorker, workerPlan, predicatePlan, callbackPlan, arithmeticLambda, workerRefs, scalarLeaf, entryOrder, foldOrder, streamWorker, selectExact, affineLoop, quadratic) where

import Uhs.Core
import Uhs.Index
import Uhs.Type (Scheme(..),Type(..),intFunctionArity)

data Target = Target String Int (Names Int) Bool [(Int,Int)]

-- The empty name denotes a self-call. References to other workers must
-- keep their unboxed entries reachable even with no remaining boxed uses.
workerRefs :: IntBody -> [String]
workerRefs (KReturn x) = refs x
workerRefs (KLet _ x next) = refs x ++ workerRefs next
workerRefs (KIf _ x y t f) = refs x ++ refs y ++ workerRefs t ++ workerRefs f

refs :: IntTerm -> [String]
refs (KCall xs) = "" : concatMap refs xs
refs (KDirect n xs) = n : concatMap refs xs
refs (KApply _ xs) = concatMap refs xs
refs (KBin _ x y) = refs x ++ refs y
refs (KSelect _ x y t f) = concatMap refs [x,y,t,f]
refs _ = []

scalarLeaf :: IntBody -> Bool
scalarLeaf (KReturn (KCall xs)) = all (null . refs) xs
scalarLeaf (KReturn x) = null (refs x)
scalarLeaf (KLet _ x next) = null (refs x) && scalarLeaf next
scalarLeaf (KIf _ x y t f) = null (refs x) && null (refs y) && scalarLeaf t && scalarLeaf f

-- Strictness alone does not order competing evaluations. Read only the
-- unconditional prefix of the first test or result. Stop at a call, a
-- conditional, or a possibly floated let. When all arguments are required
-- we can complete the order if at most one slot is still missing.
entryOrder :: Int -> IntBody -> Maybe [Int]
entryOrder arity body = case [i | i <- [1..arity],not (i `elem` prefix)] of
  _:_:_ -> Nothing
  rest -> Just (prefix ++ rest)
  where prefix = entryPrefix body

entryPrefix :: IntBody -> [Int]
entryPrefix body = unique (case body of
  KReturn x -> visit x []
  KIf _ x y _ _ -> visit x (visit y [])
  KLet _ _ _ -> [])
  where
    visit (KSlot i) more = i:more
    visit (KLit _) more = more
    visit (KBin _ x y) more = visit x (visit y more)
    visit (KSelect _ x y _ _) _ = visit x (visit y [])
    visit _ _ = []
    unique [] = []
    unique (x:xs) = x : unique (filter (/=x) xs)

-- A strict fold demands the step result, not necessarily the seed or
-- element. Unbox both only for a total, call-free step that demands both
-- on every path, and preserve which one is entered first.
foldOrder :: IntBody -> Maybe Bool
foldOrder w | null (workerRefs w) && defined [] w && demanded w 1 && demanded w 2 =
  case entryOrder 2 w of
    Just [1,2] -> Just False
    Just [2,1] -> Just True
    _ -> Nothing
foldOrder _ = Nothing

-- Even a terminating fold may ignore part of the initial state. Every
-- nonliteral input must occur in the first unconditional demand prefix,
-- in the same order in which the generated entry loads it. From then on
-- the state transitions are total scalar terms.
streamWorker :: String -> [String] -> [Expr] -> Expr -> Maybe Expr
streamWorker name args actual body = do
  (_,w) <- workerPlan Vacant name args body
  let n = length args
      loads = maybe [1..n] id (entryOrder n w)
      dynamic i = case actual !! (i-1) of { Lit (LInt _) -> False; _ -> True }
      safe = length actual == n && filter dynamic loads == filter dynamic (entryPrefix w)
  if scalarLeaf w && safe && "" `elem` workerRefs w
    then Just (RunKernel actual (LWorker False w Nothing)) else Nothing

-- If an argument is only conditionally demanded, specialize the loop only
-- for inputs that are already values. Every transition must then be total:
-- no suspended calls except the tail transfer itself.
workerPlan :: Names Int -> String -> [String] -> Expr -> Maybe (Bool,IntBody)
workerPlan known name params expr = case workerBody (Target name (length params) known False []) params expr of
  Right body | not (defined [] body) -> Nothing
             | all (demanded body) [1..length params] -> Just (True,body)
             | "" `elem` workerRefs body && scalarLeaf body -> Just (False,body)
  _ -> Nothing

-- Anonymous lambdas lack a named scheme. A tree of machine primitives
-- fixes all used operands to Int; require every parameter and no free
-- values. Preserve the original entry for lazy operands and deep updates.
arithmeticLambda :: String -> [String] -> Expr -> Maybe Entry
arithmeticLambda name ps body | length ps <= 4 = case selectWorker name ps body of
  Just w@(KReturn x@(KBin _ _ _)) | machine x -> Just (Guarded False w)
  _ -> Nothing
  where
    machine (KSlot _) = True
    machine (KLit _) = True
    machine (KBin op a b) = op `elem` ["+","-","*","div","mod","quot","rem"] && machine a && machine b
    machine _ = False
arithmeticLambda _ _ _ = Nothing

-- The loop guard checks each function slot against the emitted module's
-- closed, total scalar entries. The loop carries only integer IDs and can
-- permute same-arity functions, never replace one by a computed closure.
callbackPlan :: Scheme -> String -> [String] -> Expr -> Maybe Entry
callbackPlan (Scheme [] ty) name ps body = do
  slots <- signature 1 ty
  let transfer (i,x) = case lookup i slots of
        Just k -> case x of { KSlot j -> lookup j slots == Just k; _ -> False }
        Nothing -> noSelf x
      safe (KReturn (KCall xs)) = all transfer (zip [1..] xs)
      safe (KReturn x) = noSelf x
      safe (KLet _ x rest) = noSelf x && safe rest
      safe (KIf _ a b t f) = noSelf a && noSelf b && safe t && safe f
  if null slots then Nothing else case workerBody (Target name (length ps) Vacant False slots) ps body of
    Right w | safe w && defined [] w && "" `elem` workerRefs w -> Just (Dynamic slots w)
    _ -> Nothing
  where
    signature i (TFun (TCon "Int") t) = signature (i+1) t
    signature i (TFun f t) | k > 0 && k <= 4 = fmap ((i,k):) (signature (i+1) t)
      where k = intFunctionArity (Scheme [] f)
    signature i (TCon "Int") | i == length ps + 1 = Just []
    signature _ _ = Nothing
callbackPlan _ _ _ _ = Nothing

-- A guarded predicate starts only on evaluated arguments. Its local
-- arithmetic may be speculative, but a call or division with no nonzero
-- proof must be demanded before any branch can bypass it. The next
-- iteration's arguments must themselves be total and free of calls.
predicatePlan :: Names Int -> String -> [String] -> Expr -> Maybe Entry
predicatePlan known name params expr = case workerBody (Target name (length params) known True []) params expr of
  Right body | not (safe body) -> Nothing
             | scalarLeaf body && strict body && defined [] body &&
               all (demanded body) [1..length params] -> Just (Replace (LWorker True body Nothing))
             | "" `elem` workerRefs body -> Just (Guarded True body)
  _ -> Nothing
  where
    strict (KLet i _ rest) = demanded rest i && strict rest
    strict (KIf _ _ _ t f) = strict t && strict f
    strict _ = True
    total x = null (refs x) && valid [] x
    safe (KReturn (KCall xs)) = all total xs
    safe (KReturn (KLit n)) = n == 0 || n == 1
    safe (KReturn _) = False
    safe (KIf _ a b t f) = noSelf a && noSelf b && safe t && safe f
    safe (KLet i x next) = (total x || (noSelf x && needed [i] next)) && safe next
    -- Propagate the set of slots that would demand this value. Walk the
    -- continuation once, even if many subsequent lets depend on it.
    needed slots (KLet j x rest)
      | first slots x = needed (j:slots) rest
      | otherwise = total x && needed slots rest
    needed slots (KIf _ a b _ _) = pair slots a b
    needed _ _ = False
    pair slots a b = first slots a || (total a && first slots b)
    first slots (KSlot j) = j `elem` slots
    first slots (KBin _ a b) = pair slots a b
    first slots (KSelect _ a b _ _) = pair slots a b
    first _ _ = False

noSelf :: IntTerm -> Bool
noSelf x = not ("" `elem` refs x)

-- Slot numbers refer to immutable values within one worker iteration.
-- An equation that failed a zero pattern supplies the same fact as an
-- explicit comparison. No assumption crosses a call or the loop back edge.
defined :: [Int] -> IntBody -> Bool
defined facts (KReturn x) = valid facts x
defined facts (KLet _ x next) = valid facts x && defined facts next
defined facts (KIf op a b t f) = valid facts a && valid facts b &&
  branch defined facts op a b t f

branch :: ([Int] -> a -> Bool) -> [Int] -> String -> IntTerm -> IntTerm -> a -> a -> Bool
branch check facts op x y yes no = case (x,y) of
  (KSlot i,KLit 0) -> nonzero i
  (KLit 0,KSlot i) -> nonzero i
  _ -> check facts yes && check facts no
  where
    nonzero i = if op `elem` ["/=","<",">"] then check (i:facts) yes && check facts no
                else check facts yes && check (i:facts) no

valid :: [Int] -> IntTerm -> Bool
valid facts (KCall xs) = all (valid facts) xs
valid facts (KDirect _ xs) = all (valid facts) xs
valid facts (KApply _ xs) = all (valid facts) xs
valid facts (KSelect op a b t f) = valid facts a && valid facts b && branch valid facts op a b t f
valid facts (KBin op a b) = valid facts a && valid facts b &&
  (op `elem` ["+","-","*","min","max"] || case b of
    KLit n -> n /= 0
    KSlot i -> i `elem` facts
    _ -> False)
valid _ _ = True

-- The graph has already checked the complete Int signature and arity.
selectWorker :: String -> [String] -> Expr -> Maybe IntBody
selectWorker name params expr = case workerPlan Vacant name params expr of
  Just (True,body) -> Just body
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
    simple (KBin "mod" a (KLit m)) = m > 0 && simple a
    simple (KBin op a b) = op `elem` ["+","-","*"] && simple a && simple b
    simple _ = True
    valid (KReturn (KCall args)) = all simple args
    valid (KReturn v) = simple v
    valid (KLet _ v body) = simple v && valid body
    valid (KIf _ a b t f) = simple a && simple b && valid t && valid f

-- A parameter may be unboxed only if every returning path demands it.
-- The recursive case is induction on finite evaluations: each completed
-- recursive call has a smaller evaluation tree and needs all its arguments.
-- A direct callee has already proved demand for every argument.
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
      KDirect _ args -> any uses args
      KApply j args -> i == j || any uses args
      KSelect _ a b t f -> uses a || uses b || (uses t && uses f)

workerBody :: Target -> [String] -> Expr -> Either () IntBody
workerBody target params (Match scruts clauses) = do
  args <- mapM scrutinee scruts
  if args == params then equations clauses else Left ()
  where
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
          lower = lowerBody target env
      if length ps /= length params then Left () else case (concatMap snd fields,rhs) of
        ([],Body e) -> lower e
        ([(i,n)],Body e) -> do
          yes <- lower e
          no <- equations rest
          pure (KIf "==" (KSlot i) (KLit n) yes no)
        ([],Guards gs) -> guarded env gs (equations rest)
        _ -> Left ()
    guarded _ [] fallback = fallback
    guarded env ((g,e):gs) fallback = case g of
      Var name | name == "otherwise" || name == "True" -> lowerBody target env e
      _ -> lowerTest target env g (lowerBody target env e) (guarded env gs fallback)
workerBody _ _ _ = Left ()

lowerTest :: Target -> [(String,Int)] -> Expr -> Either () IntBody -> Either () IntBody -> Either () IntBody
lowerTest target env (App (Var "not") g) yes no = lowerTest target env g no yes
lowerTest target env (App (App (Var op) a) b) yes no | op == "&&" || op == "||" = do
  -- Use conditional expressions for the operands, not copies of the
  -- continuations. The right operand must stay inside the selected arm.
  let bit n = Right (KReturn (KLit n))
  right <- lowerTest target env b (bit 1) (bit 0) >>= selection
  let more = Right (KReturn right)
  left <- if op == "&&" then lowerTest target env a more (bit 0)
                        else lowerTest target env a (bit 1) more
  x <- selection left
  t <- yes
  f <- no
  pure (KIf "/=" x (KLit 0) t f)
lowerTest target env (App (App (Var op) a) b) yes no
  | op `elem` ["==","/=","<","<=",">",">="] = do
    x <- lowerTerm target env a
    y <- lowerTerm target env b
    t <- yes
    f <- no
    pure (KIf op x y t f)
lowerTest _ _ _ _ _ = Left ()

selection :: IntBody -> Either () IntTerm
selection (KIf op x y (KReturn t) (KReturn f)) | all noSelf [x,y,t,f] = Right (KSelect op x y t f)
selection _ = Left ()

lowerBody :: Target -> [(String,Int)] -> Expr -> Either () IntBody
lowerBody target@(Target _ _ _ predicate _) env expr = case expr of
  Var "True" | predicate -> yes
  Var "False" | predicate -> no
  App (App (Var "&&") a) b | predicate -> lowerTest target env a (lowerBody target env b) no
  App (App (Var "||") a) b | predicate -> lowerTest target env a yes (lowerBody target env b)
  App (App (Var op) _) _ | predicate && op `elem` ["==","/=","<","<=",">",">="] ->
    lowerTest target env expr yes no
  Match [g] [Clause [PCon "True" []] (Body yes),Clause [PCon "False" []] (Body no)] ->
    lowerTest target env g (lowerBody target env yes) (lowerBody target env no)
  -- Follow seq order, even within a group. The term checker sees only
  -- preceding slots, so cycles and dependencies on later values fail.
  Let bs (App (App (Var "seq") (Var n)) next)
    | Just rhs <- lookup n [(v,e) | Bind v e <- bs],
      not (any (`elem` [v | Bind v _ <- bs]) (freeVarsExpr rhs)) ->
      bind True n rhs [b | b@(Bind v _) <- bs,v /= n] next
  Let (Bind n rhs:bs) next -> bind False n rhs bs next
  _ -> fmap KReturn (lowerTerm target env expr)
  where
    yes = Right (KReturn (KLit 1))
    no = Right (KReturn (KLit 0))
    bind strict n rhs rest next = do
      value <- lowerTerm target env rhs
      let slot = length env + 1
      body <- lowerBody target ((n,slot):env) (if null rest then next else Let rest next)
      if predicate || strict || (demanded body slot && noSelf value)
        then pure (KLet slot value body) else Left ()

lowerTerm :: Target -> [(String,Int)] -> Expr -> Either () IntTerm
lowerTerm target@(Target self arity known _ callbacks) env = term
  where
    term (Lit (LInt n)) = Right (KLit n)
    term (Var name) = case lookup name env of
      Just i -> Right (KSlot i)
      Nothing -> Left ()
    term (App (App (Var op) a) b) | op `elem` ["+","-","*","div","mod","quot","rem","min","max"] = do
      x <- term a
      y <- term b
      pure (KBin op x y)
    -- A C conditional can keep both alternatives lazy only when neither
    -- needs statement-level code (in particular, a recursive continuation).
    term (Match [g] [Clause [PCon "True" []] (Body a),Clause [PCon "False" []] (Body b)]) = do
      choice <- lowerTest target env g (fmap KReturn (term a)) (fmap KReturn (term b))
      selection choice
    term e = call e []
    call (App f a) args = call f (a:args)
    call (Var name) args | name == self && length args == arity = fmap KCall (mapM term args)
    call (Var name) args | not (null callbacks), Just i <- lookup name env,
        lookup i callbacks == Just (length args) = fmap (KApply i) (mapM term args)
    call (Var name) args | Just n <- findName name known, n == length args = do
      xs <- mapM term args
      if all noSelf xs then Right (KDirect name xs) else Left ()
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
        in Just (LKernel [(i-1,False),(s-1,False)] code)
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
