-- Bounded specializations for calls with a known function or instance.
-- Only scalar copies are admitted. The ordinary entry remains available
-- to partial applications, escaping functions and other instantiations.
module Uhs.Static (versions, fits) where

import Uhs.Core
import Uhs.Index
import Uhs.Type (Scheme(..), Type(..), intFunctionArity, isQualifiedFunction)
import Uhs.Worker (workerPlan)

type Request = (String,Int,String) -- callee, static position, actual argument

-- At most two variants per definition and 32 per program. Do not search
-- generated variants again. All keys are renamed IDs, never source names.
versions :: Names Scheme -> [Bind] -> [(Request,Bind,Scheme)]
versions types bs = take 32 [result | group <- groupNames owner sites,
    request <- take 2 (map head (groupNames argument group)),Just result <- [make request]]
  where
    owner (n,_,_) = Just n
    argument (_,_,v) = Just v
    defs = indexNames [(n,e) | Bind n e <- bs]
    candidates = indexNames [(n,(length ps,i,k)) | Bind n rhs@(Lam _ _) <- bs,
      (ps,_) <- [lambdaSpine rhs], length ps >= 2,Just (i,k) <- [position n (length ps)]]
    position n _ | isQualifiedFunction n = Just (0,0)
    position n count = case findName n types of
      Just (Scheme [] t) -> slot 0 count t
      _ -> Nothing
    slot i count (TFun (TCon "Int") t) = slot (i+1) count t
    slot i count (TFun f t) | k > 0 && i+1+rest == count && (rest > 0 || t == TCon "Int") = Just (i,k)
      where k = intFunctionArity (Scheme [] f)
            rest = intFunctionArity (Scheme [] t)
    slot _ _ _ = Nothing
    sites = foldr binding [] bs
    binding (Bind _ e) = scan [] e
    scan args (App f x) rest = scan (x:args) f (scan [] x rest)
    scan args@(_:_) (Var n@('\0':_)) rest = case findName n candidates of
      Just (arity,i,k) | arity == length args,Var v:_ <- drop i args, valid k v -> (n,i,v):rest
      _ -> rest
    scan _ (Lam _ e) rest = scan [] e rest
    scan _ (Let xs e) rest = foldr binding (scan [] e rest) xs
    scan _ (Match xs cs) rest = foldr (scan []) (foldr row rest cs) xs
    scan _ _ rest = rest
    row (Clause _ (Body e)) rest = scan [] e rest
    row (Clause _ (Guards gs)) rest = foldr (\(g,e) r -> scan [] g (scan [] e r)) rest gs
    row _ rest = rest
    valid 0 v = take 9 v == "\0intDict:"
    valid k v = maybe 0 intFunctionArity (findName v types) == k && not (isQualifiedFunction v)
    make key@(n,i,v) = do
      rhs <- findName n defs
      value <- findName v defs
      let (args,body) = lambdaSpine rhs
          name = "\0static:" ++ n ++ ":" ++ v
          ps = omit i args
          int = TCon "Int"
          sig = Scheme [] (foldr (\_ t -> TFun int t) int ps)
      case body of
        Match xs cs | [a | Var a <- xs] == args && length xs == length args && fits 160 body -> do
          rows <- mapM (specialize n name i v value) cs
          let copy = Match (map Var ps) rows
              known = if i == 0 && isQualifiedFunction n then Vacant else
                indexNames [(v,maybe 0 intFunctionArity (findName v types))]
          -- Reject open lambdas, captured variables, non-scalar operations
          -- and changed recursive arguments before exposing an alternative.
          _ <- workerPlan known name ps copy
          pure (key,Bind name (foldr Lam copy ps),sig)
        _ -> Nothing

omit :: Int -> [a] -> [a]
omit i xs = take i xs ++ drop (i+1) xs

-- Retain local value sharing, but never duplicate local function IDs used
-- by the interprocedural demand table. Generated comparison lambdas are
-- the only binders inside an application that can be discharged here.
fits :: Int -> Expr -> Bool
fits limit body = size body limit >= 0
  where
    size _ n | n <= 0 = -1
    size (App f x) n = size x (size f (n-1))
    size (Lam _ x) n = size x (n-1)
    size (Let bs e) n = size e (spend binding bs (n-1))
    size (Match xs cs) n = spend row cs (spend size xs (n-1))
    size _ n = n-1
    binding (Bind _ (Lam _ _)) _ = -1
    binding (Bind _ e) n = size e (n-1)
    row (Clause _ (Body x)) n = size x (n-1)
    row (Clause _ (Guards gs)) n = spend (\(g,x) k -> size x (size g (k-1))) gs n
    row _ _ = -1
    spend _ [] n = n
    spend f (x:xs) n = if n <= 0 then -1 else spend f xs (f x n)

specialize :: String -> String -> Int -> String -> Expr -> Clause -> Maybe Clause
specialize original name i actual value (Clause ps rhs) = case drop i ps of
  PVar x:_ -> Just (Clause (omit i ps) (right x rhs))
  PWild:_ -> Just (Clause (omit i ps) rhs)
  _ -> Nothing
  where
    dict = take 9 actual == "\0intDict:"
    right x (Body e) = Body (go x e)
    right x (Guards gs) = Guards [(go x g,go x e) | (g,e) <- gs]
    right _ r = r
    go x (Var v) | v == x = Var actual
    go x e@(App _ _) = spine x e []
    go x (Let bs body) = Let [Bind v (go x e) | Bind v e <- bs] (go x body)
    go x (Match xs cs) = Match (map (go x) xs) [Clause pats (right x r) | Clause pats r <- cs]
    go _ e = e
    spine x (App f a) args = spine x f (a:args)
    spine x (Var f) args | f == original && length args == length ps,
      Var v:_ <- drop i args, v == x = foldl App (Var name) (map (go x) (omit i args))
    spine x (Var f) (a:args) | dict && (f == "fst" || f == "snd"),
      Just result <- project x (App (Var f) a) = case (result,args) of
        (Var "id",[arg]) -> go x arg
        _ -> foldl App result (map (go x) args)
    -- orderOp builds a comparison with an Ordering tag. A canonical Int
    -- instance has a total order, so this test has a primitive equivalent.
    spine x (Lam _ (Lam _ (Match _ [Clause [PVar l,PVar r] (Body
      (App (App (Var test) (App (App cmp (Var a)) (Var b))) (Var tag)))]))) [u,v]
      | dict && l == a && r == b,Just (Lam _ _) <- project x cmp,
        Just op <- lookup (test,tag) comparisons = App (App (Var op) (go x u)) (go x v)
    spine x f args = foldl App (go x f) (map (go x) args)
    comparisons = [((test,"#Uhs.Base." ++ k),op) | (k,yes,no) <- [("LT","<",">="),("GT",">","<="),("EQ","==","/=")],
                     (test,op) <- [("==",yes),("/=",no)]]
    project x (Var v) | x == v = Just value
    project x (App (Var f) e) = case project x e of
      Just (App (App (Var "(,)") a) b) | f == "fst" -> Just a
                                      | f == "snd" -> Just b
      _ -> Nothing
    project _ _ = Nothing
