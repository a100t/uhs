-- A bounded equality graph per application region. No e-class spans a
-- binder. Congruence uses child class IDs; a hash is never an equality test.
module Uhs.EGraph (optimizeModule) where

import Uhs.Core
import Uhs.Demand (demands)
import Uhs.Ast (HsDecl)
import Uhs.Fusion (fuseLoops, treeRules, rangeMap, rangeUse, listReducer, strictFold, producerFold)
import Uhs.Index
import Uhs.Kernel (kernelPlans)
import Uhs.Static (versions)
import Uhs.Type (TypeInfo(..), Scheme(..), Type(..), intFunctionArity)
import Uhs.Worker (selectWorker, workerPlan, predicatePlan, callbackPlan, arithmeticLambda, scalarLeaf, entryOrder, selectExact, affineLoop, quadratic)

-- All rule families share the same extractor. Cost is in relative units,
-- with stable ties so a neutral expansion never displaces the input.
data Choice a = Choice Int a

cheapest :: [Choice a] -> Choice a
cheapest = foldl1 (\a@(Choice i _) b@(Choice j _) -> if j < i then b else a)

-- Worker and fusion rules have different proof obligations. Keep both the
-- original and extracted body available: inlining can hide a producer.
selectEntry :: Names Scheme -> [HsDecl] -> CoreModule -> [Bind] -> String -> [String] -> Expr -> Maybe Entry
selectEntry types ds core@(CoreModule bs _) optimized = select
  where
    plans = kernelPlans types ds
    fused = fuseLoops core
    originals = indexNames [(n,strip e) | Bind n e <- bs]
    strip (Lam _ e) = strip e
    strip e = e
    -- Resolve terminal workers before admitting calls to them. Reuse the
    -- *selected* entry: fusion and affine alternatives have different ABIs.
    standalone = [(n,length args,entry,w) | Bind n rhs@(Lam _ _) <- optimized,
      Just sig <- [findName n types],intFunctionArity sig > 0,
      (args,body) <- [lambdaSpine rhs],Just entry@(Replace (LWorker False w Nothing)) <- [choose Vacant n args body]]
    terminals = indexNames [(n,entry) | (n,_,entry,_) <- standalone]
    known = indexNames [(n,k) | (n,k,_,w) <- standalone,scalarLeaf w]
    -- Guarded tests may call a self-contained reduction as well. These
    -- entries cannot call out to the caller or introduce a native cycle.
    tests = indexNames [(n,k) | (n,k,_,_) <- standalone]
    select n args body | take 8 n == "\0closure" = arithmeticLambda n args body
    select n args body = case candidate of
      Just (Replace (LWorker p w Nothing)) | Nothing <- entryOrder (length args) w -> Just (Guarded p w)
      _ -> candidate
      where candidate = case findName n terminals of
              Just entry -> Just entry
              Nothing -> choose known n args body
    choose calls n args body =
      let original = maybe body id (findName n originals)
          sig = findName n types
          arity = maybe 0 intFunctionArity sig
          exact = Scheme [] (foldr (\_ -> TFun (TCon "Integer")) (TCon "Integer") args)
          predicate = Scheme [] (foldr (\_ -> TFun (TCon "Int")) (TCon "Bool") args)
          sameType (Scheme [] a) (Scheme [] b) = a == b
          sameType _ _ = False
          -- Kernel plans describe individual source equations. Only the
          -- grouped Core match tells us whether that equation stands alone.
          single = case original of { Match _ [_] -> True; _ -> False }
          workers = [w | arity > 0,arity == length args,Just w <- [workerPlan calls n args body]]
          candidates = Choice 100 Nothing :
            [Choice 8 (Just (Replace (LKernel (zip [0..] kinds) code))) | single, Just (kinds,code) <- [findName n plans]] ++
            [Choice 6 (Just (Replace (LWorker False w Nothing))) | (True,w) <- workers] ++
            [Choice 10 (Just (Guarded False w)) | (False,w) <- workers] ++
            [Choice 7 (Just entry) | Just s <- [sig],sameType s predicate,Just entry <- [predicatePlan tests n args body]] ++
            [Choice 15 (Just entry) | arity == 0,Just s <- [sig],Just entry <- [callbackPlan s n args body]] ++
            [Choice 1 (Just (Replace e)) | arity == 2,(True,w) <- workers,Just e <- [affineLoop w]] ++
            [Choice 3 (Just (Replace e)) | arity == 1,Just source <- [findName n originals],Just e <- [fused source]] ++
            [Choice 12 (Just (Checked w)) | Just s <- [sig],sameType s exact,Just w <- [selectExact n args body]]
      in case cheapest candidates of { Choice _ result -> result }

-- Interned nodes are atoms or applications of two equivalence classes.
-- Bottom-up construction means a class is complete before a parent uses
-- it. Keep the original form of a losing alternative: a consumer may
-- still be able to eliminate it entirely (e.g. length after map).
data ENode = Atom Expr | Apply EClass EClass | Alias EClass
data EClass = Class Int [ENode] (Choice Expr)
type Key = (String,Int,Int)
data Graph = Graph Int [(Key,EClass)]

ident :: EClass -> Int
ident (Class i _ _) = i

extract :: EClass -> Expr
extract (Class _ _ (Choice _ e)) = e

views :: EClass -> [Expr]
views c@(Class _ nodes _) = extract c : case nodes of
  [_] -> []
  _ -> take 2 [x | node <- nodes,Choice n x <- [price node],n > cost c]

cost :: EClass -> Int
cost (Class _ _ (Choice n _)) = n

price :: ENode -> Choice Expr
price (Atom x@(RunKernel args (LWorker _ _ _))) = Choice (2 + length args) x
price (Atom x) = Choice 1 x
price (Alias (Class _ _ best)) = best
price (Apply f x) = Choice (cost f + cost x + charge (extract f)) (App (extract f) (extract x))
  where
    -- Price indirect calls, list construction and partial applications above
    -- register arithmetic. An application spine pays the call charge once.
    charge (Var op) | take 6 op == "\0fold:" || op `elem` ["\0polyRange","\0periodicSum"] = 1
                    | op `elem` ["+","-","*","==","/=","<",">","<=",">=","&&","||"] = 1
                    -- An identity map here is a direct list scan. Prefer it
                    -- to the equally long library call with its local loop.
                    | op == "\0foldMap" = 10
                    | op `elem` ["map","foldr","enumFromTo","length"] = 30
                    | otherwise = 12
    charge _ = 1

leaf :: Expr -> Graph -> (EClass,Graph)
leaf e g@(Graph i table) = case e of
  Var n -> intern (n,0,0)
  Lit (LInt k) -> intern ("",k,1)
  _ -> (cls,Graph (i+1) table)
  where
    cls = Class i [Atom e] (price (Atom e))
    intern key = case lookup key table of
      Just c -> (c,g)
      Nothing -> (cls,Graph (i+1) ((key,cls):table))

type Template = ([String],Expr,Int)

data Fact = TreeCall String Expr Expr | RangeView (Expr,Expr,String) | Measured String

-- Restrict substitution to small binder-free bodies. Parameter references
-- are unique after renaming; no capture or fresh-name supply is needed.
template :: Bind -> [(String,Template)]
template (Bind name rhs) = collect [] rhs
  where
    collect args (Lam n e) = collect (n:args) e
    collect args (Match xs [Clause ps (Body body)])
      | not (null args) && length args == length ps && length ps == length xs &&
        [n | Var n <- xs] == reverse args && length params == length ps &&
        size <= 48 = [(name,(params,body,size))]
      where params = [n | PVar n <- ps]
            size = cost body
    collect _ _ = []
    cost (Var n) = if n == name then 49 else 1
    cost (Lit (LInt _)) = 1
    cost (Lit (LChar _)) = 1
    cost (App f x) = let n = cost f in if n > 48 then n else n + cost x
    -- Branches always exceed the ordinary inlining budget. Open one only
    -- if doing so will eliminate the result constructor on every path.
    cost (Match [g] [Clause [PCon "True" []] (Body a),Clause [PCon "False" []] (Body b)]) =
      7 + cost g + cost a + cost b
    cost _ = 49

-- Case-of-constructor, possibly underneath a small producer's decisions.
-- Require a demanding first row and consume each continuation at most once:
-- no cloning code or local binder IDs, even for a shared default branch.
unpack :: Names ConInfo -> [Clause] -> Expr -> Maybe Expr
unpack cons rows@(Clause [PCon _ _] _:_) input = fmap snd (open input)
  where
    open (Match [g] [Clause [PCon "True" []] (Body a),Clause [PCon "False" []] (Body b)]) = do
      (xs,t) <- open a
      (ys,f) <- open b
      if any (`elem` ys) xs then Nothing else
        Just (xs ++ ys,Match [g] [Clause [PCon "True" []] (Body t),Clause [PCon "False" []] (Body f)])
    open e = spine e []
    spine (App f x) args = spine f (x:args)
    spine (Var c) args = case findName c cons of
      Just (ConInfo _ _ n mask) | length args == n -> select c (zip (flags n mask) args) rows
      _ -> Nothing
    spine _ _ = Nothing
    flags 0 _ = []
    flags n [bits] = (bits `rem` 2 /= 0) : flags (n-1) [bits `quot` 2]
    flags _ wide = map (/=0) wide
    select c fields (Clause [PCon k ps] rhs:rest)
      | c /= k = select c fields rest
      | length ps == length fields = bind k fields ps rhs
    select _ fields (Clause [PWild] rhs:_) = bind "" fields (replicate (length fields) PWild) rhs
    select _ _ _ = Nothing
    bind k fields ps (Body e) | all simple ps = Just ([k],foldr field e (zip fields ps))
    bind _ _ _ _ = Nothing
    simple PWild = True
    simple (PVar _) = True
    simple _ = False
    -- seq bindings force strict fields left to right, including discarded
    -- fields. A variable-only match shares a lazy argument without forcing it.
    field ((True,x),PVar n) body = Let [Bind n x] (call "seq" (Var n) body)
    field ((True,x),_) body = call "seq" x body
    field ((False,x),PVar n) (Var v) | n == v = x
    field ((False,x),p@(PVar _)) body = Match [x] [Clause [p] (Body body)]
    field _ body = body
unpack _ _ _ = Nothing

optimizeModule :: [(String,String)] -> TypeInfo -> [HsDecl] -> CoreModule -> Either String LModule
optimizeModule prelude (TypeInfo env) ds core@(CoreModule binds cons) = do
  let optimized = map binding (copies ++ extras ++ binds)
      extracted = CoreModule optimized cons
  converted <- closureConvertWith (Just (demands extracted)) (selectEntry extended ds core optimized) extracted
  pure (guardedFusion pairs converted)
  where
    types = indexNames env
    pairs = treeRules types core
    extras = [b | (_,_,b) <- pairs]
    int = TCon "Int"
    fusedTypes = foldr (\(Bind n _) -> insertName (n,Scheme [] (TFun int (TFun int int)))) types extras
    variants = versions types binds
    copies = [b | (_,b,_) <- variants]
    extended = foldr (\(_,Bind n _,sig) -> insertName (n,sig)) fusedTypes variants
    copyTable = indexNames [(n,[(i,v,label,intFunctionArity sig) | ((_,i,v),Bind label _,sig) <- group]) |
      group@(((n,_,_),_,_):_) <- groupNames (\((f,_,_),_,_) -> Just f) variants]
    specialize (App f x) args = specialize f (x:args)
    specialize (Var n@('\0':_)) args = case findName n copyTable of
      Just choices -> [foldl App (Var label) (take i args ++ drop (i+1) args) |
        (i,v,label,arity) <- choices,arity+1 == length args,Var actual:_ <- [drop i args],v == actual]
      _ -> []
    specialize _ _ = []
    templates = indexNames (concatMap template binds)
    -- Size primitive and whether the producer unpacks an immutable view.
    -- Follow only exact aliases; e.g. a user Show method can ignore its input.
    measures = indexNames (native ++ [(n,k) | Bind n (Var f) <- binds,Just k <- [lookup f native]])
      where native = [("show",("\0shownLength",False)),("\0io:textUnpack",("\0io:textLength",True)),
                      ("\0io:bytesUnpack",("\0io:bytesLength",True))]
    -- Only bypass an unpack on the consumer's own spine. A shared list
    -- stays shared, even if its producer has a known size operation.
    unpacked (App (Var f) x) | Just (_,True) <- findName f measures = [x]
    unpacked _ = []
    mapped (App (App (Var "map") f) xs) = [(f,x) | x <- unpacked xs]
    mapped xs = [(Var "id",x) | x <- unpacked xs]
    packedFold step seed (App (App (Var "filter") p) xs) =
      [call4 "\0filterPacked" step seed p x | x <- unpacked xs]
    packedFold step seed xs = [call4 "\0foldPacked" step seed f x | (f,x) <- mapped xs]
    -- Only an unshared application spine is consumed here. A variable
    -- names the original list, which may have other readers.
    foldInputs step seed source = packedFold step seed source ++ case source of
      App (App (Var "filter") p) xs -> [call4 "\0foldFilter" step seed p xs]
      App (App (Var "map") f) xs -> [call4 "\0foldMap" step seed f xs]
      _ -> [call4 "\0foldMap" step seed (Var "id") source]
    -- The library forces the initial accumulator before the first update,
    -- whereas a user-written result-strict loop may discard it. Reuse the
    -- loop only if the seed is a value or the primitive forces it first.
    seedSafe _ (Lit _) = True
    seedSafe _ (Lam _ _) = True
    seedSafe _ (Var n) | Just (ConInfo _ _ 0 _) <- findName n constructors = True
    seedSafe (Var op) _ = op `elem` ["+","-","*"]
    seedSafe _ _ = False
    folds = indexNames [(n,order) | Bind n fun <- binds,Just order <- [strictFold n fun]]
    stream = producerFold types binds expand
    -- Unlike general inlining, stream substitution only receives fresh
    -- variables. A staged value may therefore be used more than once.
    expand (Var op) xs | op `elem` ["+","-","*"] && length xs == 2 = Just (foldl App (Var op) xs)
    expand (Var n) xs = findName n templates >>= instantiate xs
    expand (Lam p e@(App _ _)) xs = expand (Lam p (Match [Var p] [Clause [PVar p] (Body e)])) xs
    expand fn@(Lam _ _) xs = case template (Bind "" fn) of
      [(_,t)] -> instantiate xs t
      _ -> Nothing
    expand _ _ = Nothing
    instantiate xs (ps,body,_) = if length xs == length ps then Just (replace (zip ps xs) body) else Nothing
    constructors = indexNames [(n,c) | c@(ConInfo n _ _ _) <- cons]
    reducers = indexNames [(n,step) | b <- binds,(n,step) <- listReducer b,
      Just (Scheme [] (TFun (TList (TCon "Int")) (TFun (TCon "Int") (TCon "Int")))) <- [findName n types]]
    -- Use the same demand and type proof as the ordinary worker. The
    -- range endpoints may be arbitrary expressions, evaluated exactly once.
    unary = indexNames [(n,worker) | Bind n (Lam arg body) <- binds,
      Just sig <- [findName n types],intFunctionArity sig == 1,
      Just worker <- [selectWorker n [arg] body]]
    sums (Var f) a b = case findName f unary >>= quadratic of
      Just (p,q,r) -> [foldl App (call "\0polyRange" a b) (map (Lit . LInt) [p,q,r])]
      _ -> []
    sums f@(Lam x body) a b = case period x body of
      Just d | d > 0 -> [call4 "\0periodicSum" f (Lit (LInt d)) a b]
      _ -> []
    sums _ _ _ = []
    call4 op f d a b = App (App (call op f d) a) b
    -- A pure function of a periodic input has the same period. Do not
    -- infer a period through wrapped arithmetic *before* the modulo.
    period _ (Lit (LInt _)) = Just 0
    period x (App (App (Var "mod") (Var y)) (Lit (LInt d))) | x == y && d > 0 = Just d
    period x (App (Var f) a) | Just _ <- findName f unary = period x a
    period x (App (App (Var op) a) b) | op `elem` ["+","-","*"] = case (period x a,period x b) of
      (Just p,Just q) | p == q || p == 0 || q == 0 -> Just (max p q)
      _ -> Nothing
    period _ _ = Nothing
    binding (Bind n e) = Bind n (opt [] e)
    clause env (Clause ps r) = Clause ps (case r of
      Body e -> Body (opt env e)
      Trial e -> Trial (opt env e)
      Guards gs -> Guards [(opt env g,opt env b) | (g,b) <- gs])
    opt env e = case e of
      App _ _ -> extract (fst (build env 3 e (Graph 1 [])))
      Lam n body -> Lam n (opt env body)
      Let bs body | null (drop 8 bs), Just smaller <- contract bs body -> opt env smaller
      Let bs body ->
        let facts = [(n,TreeCall p x y) | Bind n (App (App (Var p) x) y) <- bs,atom x,atom y,
                     any (\(producer,_,_) -> p == producer) pairs]
            -- Share lazy endpoints even when a list has several consumers.
            -- A use which cannot be fused still gets the original spine.
            ranges = [(n,a,b,code) | Bind n rhs <- bs,Just (a,b,code) <- [rangeMap rhs]]
            lower n = "\0lo:" ++ n
            upper n = "\0hi:" ++ n
            spans = [(n,RangeView (Var (lower n),Var (upper n),code)) | (n,_,_,code) <- ranges]
            bounds = concat [[Bind (lower n) a,Bind (upper n) b] | (n,a,b,_) <- ranges]
            share n (App m _) | n `elem` map fst spans = App m (call "enumFromTo" (Var (lower n)) (Var (upper n)))
            share _ rhs = rhs
            -- Share the size thunk across length consumers. If the list also
            -- escapes, measure that same list rather than copying its producer.
            widths = take 8 [(n,Measured ("\0width:" ++ n)) | Bind n (App (Var f) _) <- bs,
                             Just _ <- [findName f measures]]
            scope = widths ++ spans ++ facts ++ env
            defs = [Bind n (opt scope (share n rhs)) | Bind n rhs <- bounds ++ bs]
            result = opt scope body
            used = freeVarsExpr result ++ concatMap (\(Bind _ e) -> freeVarsExpr e) defs
            size n (App (Var f) x) | Just (k,_) <- findName f measures,not (n `elem` used) = App (Var k) x
            size n _ = App (Var "length") (Var n)
            sizes = [Bind w (size n rhs) | Bind n rhs <- defs,Just (Measured w) <- [lookup n widths]]
        in liveLet (if null widths then defs else defs ++ sizes) result
      Match [p] cs@(Clause [PCon _ _] _:_) ->
        let input = opt env p
            rows = map (clause env) cs
            -- Charge a call and allocation, plus each test and field load
            -- that disappears from the consumer's decision tree.
            tests = sum [4 + length ps | Clause [PCon _ ps] _ <- cs]
            original = Choice (24 + tests) (Match [input] rows)
            choices = [Choice size out | (size,x) <- (0,input) : producer input [],
                          Just out <- [unpack constructors rows x]]
        in case cheapest (original:choices) of { Choice _ result -> result }
      Match xs cs -> Match (map (opt env) xs) (map (clause env) cs)
      _ -> e
    producer (App f x) args | atom x = producer f (x:args)
    producer (Var n@('\0':_)) args@(_:_) = case findName n templates of
      Just (ps,e,size) | length ps == length args -> [(size,replace (zip ps args) e)]
      _ -> []
    producer _ _ = []
    -- Limit both rewrite depth and the size of the local congruence table.
    -- Large expressions continue in fresh regions, never dropping input.
    build env fuel (App f x) g =
      let (a,g1) = build env fuel f g
          (b,g2) = build env fuel x g1
      in join env fuel a b g2
    build env _ e g = leaf (opt env e) g
    join env fuel f x g@(Graph i table) =
      let key = ("",ident f,negate (ident x))
          original = Apply f x
          a = extract f
          b = extract x
          -- Explore at most three views of one child, never their Cartesian
          -- product. Non-decreasing expansions are always fuel limited.
          extra = if fuel == 0 || i > 64 then [] else
            specialize a [b] ++ inline a [b] ++ fuse env a b ++ concatMap (consumer a) (drop 1 (views x))
          (alts,Graph j next) = alternatives env (max 0 (fuel-1)) (rules a b ++ extra) g
          nodes = original : map Alias alts
          best@(Choice score _) = cheapest (map price nodes)
          label = case [ident c | c <- alts,cost c == score] of
            h:_ -> h
            [] -> j
          cls = Class label nodes best
      in case lookup key table of
        Just c -> (c,g)
        Nothing -> (cls,Graph (j+1) ((key,cls):take 47 next))
    alternatives _ _ [] g = ([],g)
    alternatives env fuel (e:es) g =
      let (c,g1) = build env fuel e g
          (cs,g2) = alternatives env fuel es g1
      in (c:cs,g2)
    fuse _ (App (Var "++") (App (Var "show") value)) rest = [call "shows" value rest]
    fuse _ (App (Var "++") xs) rest = [e | Just e <- [prefix 8 xs rest]]
    -- A comparison with an exactly matching take bound must stop without
    -- testing the next list cell. An unequal bound keeps ordinary equality.
    fuse _ (App (Var "==") lit@(Lit (LString s))) xs = taken s lit xs
    fuse _ (App (Var "==") xs) lit@(Lit (LString s)) = taken s lit xs
    -- Open only a short, literal list with the primitive Eq dictionary.
    -- Reusing a variable preserves sharing and || retains the search order.
    fuse _ (App (App (Var f) (Var "==")) key@(Var _)) xs
      | Just name <- lookup f prelude, name == "elem" || name == "notElem" =
        [if name == "elem" then test else App (Var "not") test | Just test <- [member 8 key xs]]
    -- Library foldl' takes a hidden Foldable conversion. Only the exact
    -- list dictionary may bypass it. The library and proved loops share
    -- the same bounded producer and scalar-step checks.
    fuse _ (App (App (App (Var k) (Var "id")) step) seed) xs | lookup k prelude == Just "foldl'" =
      [loop | Just loop <- [stream step seed xs]]
    fuse _ (App (App (Var f) a) b) c = case findName f folds of
      Nothing -> []
      Just (i,j,k) ->
        let args = [a,b,c]
            step = args !! i
            seed = args !! j
            source = args !! k
        in [loop | Just loop <- [stream step seed source]] ++ foldInputs step seed source
    fuse env (App (Var f) xs) seed =
      [rangeUse view skip step [seed] | Just step <- [findName f reducers],(view,skip) <- range env xs]
    fuse env (Var "length") (Var n) = [Var w | Just (Measured w) <- [lookup n env]]
    fuse env (Var fold) arg | fold == "head" || lookup fold prelude == Just "last" =
      [rangeUse view skip (if fold == "head" then "head" else "last") [] | (view,skip) <- range env arg]
    fuse env (Var fold) arg = case arg of
      App (App (Var p) x) y -> match p x y
      Var n -> case lookup n env of
        Just (TreeCall p x y) -> match p x y
        _ -> []
      _ -> []
      where match p x y = [call name x y | (a,b,Bind name _) <- pairs,a == p,b == fold]
    fuse _ _ _ = []
    -- Replace the terminating [] of a short, visible spine. Never chase a
    -- variable (shared or cyclic), duplicate a head or inspect the suffix.
    prefix _ (Var "[]") rest = Just rest
    prefix n (App (App (Var ":") h) t) rest | n > 0 = fmap (call ":" h) (prefix (n-1) t rest)
    prefix _ _ _ = Nothing
    taken s lit (App (App (Var f) (Lit (LInt n))) xs)
      | lookup f prelude == Just "take", n == length s = [call "\0prefixEq" xs lit]
    taken _ _ _ = []
    member _ _ (Var "[]") = Just (Var "False")
    member n key (App (App (Var ":") lit@(Lit (LString _))) xs) | n > 0 =
      fmap (call "||" (call "==" key lit)) (member (n-1) key xs)
    member _ _ _ = Nothing
    range env (Var n) = [(view,0) | Just (RangeView view) <- [lookup n env]]
    range env (App (App (Var dropFn) (Lit (LInt k))) (Var n)) | lookup dropFn prelude == Just "drop" =
      [(view,max 0 k) | Just (RangeView view) <- [lookup n env]]
    range _ e = [(view,0) | Just view <- [rangeMap e]]
    consumer (Var "length") (App (Var "reverse") xs) = [App (Var "length") xs]
    consumer (Var "length") (App (Var f) x) = [App (Var k) x | Just (k,_) <- [findName f measures]]
    consumer (Var "length") (App (App (Var "map") _) xs) = [App (Var "length") xs]
    consumer (Var "length") (App (App (Var "filter") p) xs) = [call "\0countIf" p xs]
    consumer (Var "length") (App (App (Var "concatMap") f) xs) = [call "\0flatLength" f xs]
    consumer (App (Var "\0countIf") p) (App (App (Var "concatMap") f) xs) = [App (call "\0flatCount" p f) xs]
    consumer (App (Var "\0countIf") p) xs = [call "\0countPacked" p x | x <- unpacked xs]
    consumer (Var f) (App (App (Var g) n) xs)
      | lookup f prelude == Just "last" && lookup g prelude == Just "take" = [call "\0lastTake" n xs]
    consumer (Var "length") (App (App (Var "enumFromTo") a) b) = [call "\0rangeLength" a b]
    consumer (Var "length") (Var "[]") = [Lit (LInt 0)]
    consumer (Var "null") (Var "[]") = [Var "True"]
    consumer (Var "null") (App (App (Var ":") _) _) = [Var "False"]
    consumer (Var "null") (App (App (Var "map") _) xs) = [App (Var "null") xs]
    consumer (Var "head") (App (App (Var ":") h) _) = [h]
    consumer (Var "tail") (App (App (Var ":") _) t) = [t]
    consumer (Var "fst") (App (App (Var "(,)") a) _) = [a]
    consumer (Var "snd") (App (App (Var "(,)") _) b) = [b]
    consumer (App (Var "map") f) (App (App (Var "map") g) xs) = [call "map" (call "." f g) xs]
    consumer (App (App (Var "foldr") (Var "+")) z) (App (App (Var "enumFromTo") a) b) =
      [call "+" (call "\0sumRange" a b) z]
    consumer (App (App (Var "foldr") (Var "+")) z)
          (App (App (Var "map") f) (App (App (Var "enumFromTo") a) b)) =
      [call "+" total z | total <- App (call "\0sumMapRange" f a) b : sums f a b]
    -- Only the machine Int operations are associative here. As in foldr's
    -- runtime loop, consume mapped items in order and demand the seed last.
    consumer (App (App (Var "foldr") (Var op)) z) xs | op == "+" || op == "*" =
      [call op (call (if op == "+" then "\0sumPacked" else "\0productPacked") f x) z | (f,x) <- mapped xs]
    consumer (App (App (App (Var k) (Var "id")) step) z) xs
      | lookup k prelude == Just "foldl'", seedSafe step z =
      foldInputs step z xs
    consumer _ _ = []
    rules (Var "id") x = [x]
    rules (Var "not") (App (Var "not") x) = [x]
    rules (App (Var "$") f) x = [App f x]
    rules (App (App (Var ".") f) g) x = [App f (App g x)]
    rules (App (App (Var "flip") f) y) x = [App (App f x) y]
    rules f@(App (Var op) x) y = binary op x y ++ consumer f y
    rules f x = consumer f x
    -- Never duplicate a computation or move one underneath a lambda.
    inline (App f a) xs = inline f (a:xs)
    inline (Var n@('\0':_)) xs = case findName n templates of
      Just (ps,body,size) | size <= 9 && length ps == length xs && and (zipWith (safe body) ps xs) -> [replace (zip ps xs) body]
      _ -> []
    inline f@(Lam _ _) xs = case template (Bind "" f) of
      [(_,(ps,body,size))] | size <= 9 && length ps == length xs && and (zipWith (safe body) ps xs) -> [replace (zip ps xs) body]
      _ -> []
    inline _ _ = []
    safe body n e = atom e || occurrences n body <= 1
    occurrences n (Var v) = if n == v then 1 else 0
    occurrences n (App f a) = occurrences n f + occurrences n a
    occurrences _ _ = 0
    atom (Var _) = True
    atom (Lit (LInt _)) = True
    atom (Lit (LChar _)) = True
    atom _ = False
    replace env (Var n) = maybe (Var n) id (lookup n env)
    replace env (App f x) = App (replace env f) (replace env x)
    replace env (Match [g] [Clause p (Body a),Clause q (Body b)]) =
      Match [replace env g] [Clause p (Body (replace env a)),Clause q (Body (replace env b))]
    replace _ e = e

-- Open a single-use list producer to its consumer without duplicating it.
-- Never substitute under a binder or across a recursive dependency.
contract :: [Bind] -> Expr -> Maybe Expr
contract bs body = case [(n,rhs) | Bind n rhs@(App _ _) <- bs,producer rhs,
    uses n body == 1,not (any (\(Bind _ e) -> n `elem` freeVarsExpr e) bs)] of
  (n,rhs):_ ->
    let subst (App f x) = App (subst f) (subst x)
        subst (Var v) | n == v = rhs
        subst e = e
        remaining = [b | b@(Bind v _) <- bs,v /= n]
    in Just (if null remaining then subst body else Let remaining (subst body))
  [] -> Nothing
  where
    producer (App f _) = producer f
    producer (Var f) = f `elem` ["map","filter","concatMap","reverse","enumFromTo","++"]
    producer _ = False
    uses n (Var v) = if n == v then 1 else 0
    uses n (App f a) = uses n f + uses n a
    uses n e = if n `elem` freeVarsExpr e then 2 else 0

-- A producer can escape into a container and reach the fold much later.
-- Only use the equality if the actual runtime thunk is the exact application
-- we proved equivalent, with both arguments captured in order. An evaluated
-- or unrelated tree must still go through the ordinary pattern match.
guardedFusion :: [(String,String,Bind)] -> LModule -> LModule
guardedFusion [] m = m
guardedFusion pairs (LModule cs tops cons) = LModule (map attach cs) tops cons
  where
    calls = [(f,key) | LClosure key LThunk [a,b] [] (LApp (LApp (LVar f) (LVar x)) (LVar y)) <- cs,
                       a == x,b == y]
    attach cl@(LClosure n LFun [] [arg] body) =
      case [(key,worker) | (p,q,Bind worker _) <- pairs,n == q,(f,key) <- calls,p == f] of
        [] -> cl
        guards -> LClosure n LFun [] [arg] (LDispatch guards body)
    attach cl = cl

call :: String -> Expr -> Expr -> Expr
call op x y = App (App (Var op) x) y

-- Only Int primitives have these names. In particular x*0, x-x and x==x
-- may not discard bottom, and no arithmetic rule may reassociate floats.
binary :: String -> Expr -> Expr -> [Expr]
binary op x y = case (op,x,y) of
  ("+",Lit (LInt 0),_) -> [y]
  ("+",_,Lit (LInt 0)) -> [x]
  ("-",_,Lit (LInt 0)) -> [x]
  ("*",Lit (LInt 1),_) -> [y]
  ("*",_,Lit (LInt 1)) -> [x]
  ("&&",Var "True",_) -> [y]
  ("&&",Var "False",_) -> [x]
  ("&&",_,Var "True") -> [x]
  ("||",Var "False",_) -> [y]
  ("||",Var "True",_) -> [x]
  ("||",_,Var "False") -> [x]
  ("const",_,_) -> [x]
  ("++",Var "[]",_) -> [y]
  ("++",Lit (LString []),_) -> [y]
  ("++",_,Var "[]") -> [x]
  ("map",Var "id",_) -> [y]
  ("mod",App (App (Var "mod") _) (Lit (LInt n)),Lit (LInt m)) | n == m && m > 0 -> [x]
  (_,Lit (LInt a),Lit (LInt b)) -> case op of
    "+" -> int (a+b)
    "-" -> int (a-b)
    "*" -> int (a*b)
    "==" -> bool (a == b)
    "/=" -> bool (a /= b)
    "<" -> bool (a < b)
    ">" -> bool (a > b)
    "<=" -> bool (a <= b)
    ">=" -> bool (a >= b)
    _ -> []
  (_,App (App (Var inner) a) (Lit (LInt c)),Lit (LInt b))
    | inner == "*" && op == "*" -> [call "*" a (Lit (LInt (c*b)))]
    | additive inner && additive op -> [call "+" a (Lit (LInt (signed inner c + signed op b)))]
  _ -> []
  where
    int n = [Lit (LInt n)]
    bool b = [Var (if b then "True" else "False")]
    additive symbol = symbol == "+" || symbol == "-"
    signed symbol n = if symbol == "-" then negate n else n
