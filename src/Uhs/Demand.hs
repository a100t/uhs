-- A call may evaluate one argument directly if the callee's first action
-- is to demand it. A summary is (saturated arity, zero-based argument).
-- Unknown calls, lazy patterns and returning a variable prove nothing.
module Uhs.Demand (demands) where

import Uhs.Core
import Uhs.Index

type Summary = (Int,Int)

demands :: CoreModule -> String -> Int -> Int
demands (CoreModule bindings _) = lookupCall table
  where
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

lookupCall :: Names Summary -> String -> Int -> Int
lookupCall known name arity
  | arity == 2 && name `elem` ["==","/=","<",">","<=",">=","div","mod","quot","rem","seq","&&","||"] = 0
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
