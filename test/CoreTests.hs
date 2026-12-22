module CoreTests where

import qualified Uhs.Ast as A
import Uhs.Core
import Uhs.Fixity
import Uhs.Lex
import Uhs.Parse
import Uhs.Ren

main :: IO ()
main =
  let cases =
        [ ("multiple equations and guards", multipleSource, checkMultiple)
        , ("higher-order static function", "apply f x = f x\n", checkHigherOrder)
        , ("local closure capture", captureSource, checkCapture)
        , ("recursive local function", recursiveSource, checkRecursive)
        , ("constructor tags", constructorSource, checkConstructors)
        , ("compact string literal", "s = \"ab\"\n", checkString)
        , ("static thunk", "answer = 42\n", checkThunk)
        , ("do and list comprehension", featuresSource, checkFeatures)
        ]
  in case runCases cases of
    [] -> case analyse "[x, y] = [1, 2]\n" of
      Right (CoreModule [Bind s _,Bind _ (Match [Var a] _),Bind _ (Match [Var b] _)] _,_)
        | s == a && s == b -> putStrLn ("core tests: " ++ show (length cases + 1) ++ " passed")
      _ -> error "list pattern projections should share a single RHS"
    errs -> error (unlines errs)

multipleSource :: String
multipleSource =
  "f 0 = 0\n\
  \f x\n\
  \  | x > 0 = x\n\
  \  | otherwise = 0\n"

captureSource :: String
captureSource = "outer x = let k y = x + y in k\n"

recursiveSource :: String
recursiveSource =
  "outer x = let loop n = if n == 0 then x else loop (n - 1) in loop x\n"

constructorSource :: String
constructorSource = "data Maybe a = Nothing | Just a\nvalue = Just 'x'\n"

featuresSource :: String
featuresSource =
  "features xs = [x * x | x <- xs, x > 0]\n\
  \main = do\n\
  \  x <- getChar\n\
  \  putChar x\n"

analyse :: String -> Either String (CoreModule, LModule)
analyse src = case lexSource src of
  Left err -> Left err
  Right tokens -> case parseModule tokens of
    Left err -> Left err
    Right (A.HsModule sp name exports imports decls) ->
      case resolveFixities decls of
        Left err -> Left err
        Right fixed -> case renameModule (A.HsModule sp name exports imports fixed) of
          Left err -> Left err
          Right (renamed, _) -> case desugarModule renamed of
            Left err -> Left err
            Right core -> case closureConvert core of
              Left err -> Left err
              Right lifted -> Right (core, lifted)

runCases :: [(String, String, CoreModule -> LModule -> Bool)] -> [String]
runCases [] = []
runCases ((name, src, predicate) : rest) = case analyse src of
  Left err -> (name ++ ": " ++ err) : runCases rest
  Right (core, lifted) ->
    if predicate core lifted && uniqueClosureNames lifted
      then runCases rest
      else (name ++ ": unexpected Core or lifted structure") : runCases rest

checkMultiple :: CoreModule -> LModule -> Bool
checkMultiple core lifted = case core of
  CoreModule [Bind _ (Lam arg (Match [Var use] clauses))] _ ->
    arg == use && generated arg && clausesOk clauses && topFunArity lifted 1
  _ -> False
  where
    clausesOk
      [ Clause [PLit (LInt 0)] (Body _)
        , Clause [PVar _] (Guards guards)
        ] = length guards == 2
    clausesOk _ = False

checkHigherOrder :: CoreModule -> LModule -> Bool
checkHigherOrder _ (LModule closures [top] _) = case lookupClosure top closures of
  Just (LClosure _ LFun [] [_, _]
    (LMatch _ [LClause [PVar fun, PVar arg]
      (LBody (LApp (LVar funRef) (LVar argRef)))])) ->
        fun == funRef && arg == argRef
  _ -> False
checkHigherOrder _ _ = False

checkCapture :: CoreModule -> LModule -> Bool
checkCapture _ (LModule closures [top] _) = case lookupClosure top closures of
  Just (LClosure _ LFun [] [_]
    (LMatch _ [LClause [PVar outer]
      (LBody (LLet [LBind _ name LFun captured] _))])) ->
        case lookupClosure name closures of
          Just (LClosure _ LFun captured2 [_] _) ->
            captured == [outer] && captured2 == [outer]
          _ -> False
  _ -> False
checkCapture _ _ = False

checkRecursive :: CoreModule -> LModule -> Bool
checkRecursive _ (LModule closures [top] _) = case lookupClosure top closures of
  Just (LClosure _ LFun [] [_]
    (LMatch _ [LClause [PVar outer]
      (LBody (LLet [LBind loop name LFun captured] _))])) ->
        sameMembers captured [outer, loop] &&
        case lookupClosure name closures of
          Just (LClosure _ LFun captured2 [_] _) ->
            sameMembers captured2 [outer, loop]
          _ -> False
  _ -> False
checkRecursive _ _ = False

checkConstructors :: CoreModule -> LModule -> Bool
checkConstructors (CoreModule [_] infos) _ =
  hasConstructor infos "False" 4 0 &&
  hasConstructor infos "True" 5 0 &&
  hasConstructor infos "()" 6 0 &&
  hasConstructor infos "[]" 3 0 &&
  hasConstructor infos ":" 2 2 &&
  hasConstructor infos "Nothing" 10 0 &&
  hasConstructor infos "Just" 11 1
checkConstructors _ _ = False

checkString :: CoreModule -> LModule -> Bool
checkString (CoreModule [Bind _ expr] _) _ = case expr of
  Lit (LString "ab") -> True
  _ -> False
checkString _ _ = False

checkThunk :: CoreModule -> LModule -> Bool
checkThunk _ (LModule closures [top] _) = case lookupClosure top closures of
  Just (LClosure _ LThunk [] [] (LLit (LInt 42))) -> True
  _ -> False
checkThunk _ _ = False

checkFeatures :: CoreModule -> LModule -> Bool
checkFeatures _ (LModule closures topNames _) =
  length topNames == 2 && length closures >= 4

topFunArity :: LModule -> Int -> Bool
topFunArity (LModule closures [top] _) arity = case lookupClosure top closures of
  Just (LClosure _ LFun [] params _) -> length params == arity
  _ -> False
topFunArity _ _ = False

hasConstructor :: [ConInfo] -> String -> Int -> Int -> Bool
hasConstructor [] _ _ _ = False
hasConstructor (ConInfo name' tag' arity' _ : rest) name tag arity =
  (name == name' && tag == tag' && arity == arity') ||
  hasConstructor rest name tag arity

lookupClosure :: String -> [LClosure] -> Maybe LClosure
lookupClosure _ [] = Nothing
lookupClosure name (closure@(LClosure name' _ _ _ _) : rest) =
  if name == name' then Just closure else lookupClosure name rest

uniqueClosureNames :: LModule -> Bool
uniqueClosureNames (LModule closures _ _) = unique (map closureName closures)
  where
    closureName (LClosure name _ _ _ _) = name

unique :: [String] -> Bool
unique [] = True
unique (name : rest) = not (name `elem` rest) && unique rest

sameMembers :: [String] -> [String] -> Bool
sameMembers first second =
  length first == length second &&
  all (\name -> name `elem` second) first &&
  all (\name -> name `elem` first) second

generated :: String -> Bool
generated [] = False
generated (char : _) = char == '\0'

contains :: String -> String -> Bool
contains needle haystack
  | null needle = True
  | otherwise = case haystack of
      [] -> False
      _ -> prefix needle haystack || contains needle (dropOne haystack)
  where
    dropOne [] = []
    dropOne (_ : rest) = rest

prefix :: String -> String -> Bool
prefix [] _ = True
prefix _ [] = False
prefix (x : xs) (y : ys) = x == y && prefix xs ys
