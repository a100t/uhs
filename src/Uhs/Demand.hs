-- A call may evaluate one argument directly if the callee's first action
-- is to demand it. A summary is (saturated arity, zero-based argument).
-- Unknown calls, lazy patterns and returning a variable prove nothing.
module Uhs.Demand (demands) where

import Uhs.Core
import Uhs.Index

type Summary = (Int,Int)

demands :: CoreModule -> Demand
demands (CoreModule bindings cons) = Demand (lookupCall table) (prerequisite table) (value 2)
  where
    -- Bound speculative allocation, including unused arguments. Only
    -- construct up to two layers, never forcing a field or following a
    -- variable into its definition (which could be an infinite structure).
    lazyData = indexNames [(n,k) | ConInfo n _ k mask <- cons,k > 0,k <= 4,all (==0) mask]
    value _ (Var _) = True
    value _ (Lit (LInt _)) = True
    value _ (Lit (LChar _)) = True
    value depth e@(App _ _) | depth > 0 = spine e []
      where
        spine (App f x) xs | length xs < 4 = spine f (x:xs)
        spine (Var f) xs = findName f lazyData == Just (length xs) && all (value (depth-1)) xs
        spine _ _ = False
    value _ _ = False
    -- Include local functions. Renaming gives a local binder the same
    -- identity in its own recursive calls and all calls from its scope.
    functions = concatMap collect bindings
    -- Start with primitive and pattern demands. Propagate along direct
    -- forwarding calls, without assuming anything on a recursive cycle.
    table = extend (extend (extend Vacant))
    extend known = indexNames [(n,(arity,i)) | (n,arity,args,body) <- functions,
                      Just x <- [first known body], Just i <- [lookup x (zip args [0..])]]
    collect (Bind n e) = peel [] e
      where
        peel args (Lam x body) = peel (x:args) body
        peel [] body = nested body
        peel args body = (n,length args,reverse args,body) : nested body
    nested (App f a) = nested f ++ nested a
    nested (Lam _ body) = nested body
    nested (Let bs body) = concatMap collect bs ++ nested body
    nested (Match xs cs) = concatMap nested xs ++ concatMap row cs
    nested _ = []
    row (Clause _ (Body e)) = nested e
    row (Clause _ (Trial e)) = nested e
    row (Clause _ (Guards gs)) = concat [nested g ++ nested e | (g,e) <- gs]

-- Follow first demands through a small recursive group, never across a
-- cycle. Only bring primitive expressions into the current frame: arbitrary
-- function calls can need the evaluator's stack of suspended updates.
prerequisite :: Names Summary -> [Bind] -> Expr -> Maybe (String,Expr)
prerequisite known bs body | null (drop 8 bs) = follow [] body
  where
    defs = [(n,e) | Bind n e <- bs]
    follow seen e = do
      n <- first known e
      rhs <- lookup n defs
      if n `elem` seen then Nothing
        else if any (`elem` map fst defs) (freeVarsExpr rhs) then follow (n:seen) rhs
        else if simple rhs then Just (n,rhs) else Nothing
    simple (Var _) = True
    simple (Lit _) = True
    simple (App (App (Var op) x) y) = simple x && simple y &&
      op `elem` ["+","-","*","min","max","==","/=","<",">","<=",">=","div","mod","quot","rem"]
    simple (Match [g] [Clause [PCon "True" []] (Body t),Clause [PCon "False" []] (Body f)]) =
      simple g && simple t && simple f
    simple _ = False
prerequisite _ _ _ = Nothing

lookupCall :: Names Summary -> String -> Int -> Int
lookupCall known name arity
  | arity == 2 && name `elem` ["==","/=","<",">","<=",">=","min","max","div","mod","quot","rem","seq","&&","||"] = 0
  | arity == 1 && name `elem` ["not","head","tail","null","fst","snd","length","reverse"] = 0
  | otherwise = case findName name known of
      Just (n,i) | arity == n -> i
      _ -> -1

-- Follow only the first attempted row and the first guard. Later rows
-- may never run. An alias is useful only when it names the whole input.
first :: Names Summary -> Expr -> Maybe String
first known expr = case expr of
  Match xs (Clause ps rhs:_) -> case [e | (p,e) <- zip ps xs,strict p] of
    x:_ -> forced x
    [] -> case rhs of
      Body e -> alias (first known e)
      Guards ((g,_):_) -> alias (forced g)
      _ -> Nothing
    where
      alias Nothing = Nothing
      alias (Just n) = case lookup n [(x,e) | (PVar x,e) <- zip ps xs] of
        Just e -> forced e
        Nothing -> Just n
  Let _ body -> first known body
  App _ _ -> spine expr []
  _ -> Nothing
  where
    strict (PCon _ _) = True
    strict (PLit _) = True
    strict (PForce _) = True
    strict (PAs _ p) = strict p
    strict _ = False
    forced (Var n) = Just n
    forced e = first known e
    spine (App f x) args = spine f (x:args)
    spine (Var f) args = case lookup (lookupCall known f (length args)) (zip [0..] args) of
      Just e -> forced e
      _ -> Nothing
    spine _ _ = Nothing
