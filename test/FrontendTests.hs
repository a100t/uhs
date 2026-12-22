module FrontendTests where

import Uhs.Ast
import Uhs.Fixity
import Uhs.Lex
import Uhs.Parse

main :: IO ()
main = do
  src <- readFile "test/t1.hs"
  let supported = unlines (filter (/= "qops = M.Foo M.+ M.:+") (lines src))
      cases =
        [ ("t1 supported constructs", supported)
        , ("tuple expression", "x = (1, 2, 3)\n")
        , ("tuple pattern", "f (x, y) = x\n")
        , ("tuple type", "f :: (Int, Char) -> (Int, Char)\nf x = x\n")
        , ("backtick operator", "f x = g `q` x\n")
        , ("right associative chain", "x = a ^ b ^ c + d\n")
        , ("nested operator chain", "x = ((1 + 2) * 3)\n")
        , ("operator-only name", "x = foldr (+) 0 [1..10]\n")
        , ("let/in layout", "x = let y = 1\n        z = 2\n    in y + z\n")
        , ("guarded case alternatives", "f x = case x of\n  0 -> 1\n  _ | x > 0 -> 2\n    | otherwise -> 3\n")
        , ("where after do", "main = do\n  case [] of\n    xs -> do\n      print ()\n      where _ = 2\n")
        ]
  case runCases cases ++ runStructural structural of
    [] -> case rejected "qops = M.Foo M.+ M.:+\n" of
      True -> putStrLn ("frontend tests: " ++ show (length cases + length structural + 1) ++ " passed")
      False -> error "unterminated operator chain was accepted"
    errs -> error (unlines errs)

structural :: [(String, String, [HsDecl] -> Bool)]
structural =
  [ ("operator operands", "x = 1 + 2 * 3\n", \ds -> case ds of
      [HsPatBind _ _ (HsUnRhs (HsInfixApp _ (HsIntLit _ 1) ["+"]
        (HsInfixApp _ (HsIntLit _ 2) ["*"] (HsIntLit _ 3))) _)] -> True
      _ -> False)
  , ("cons pattern operands", "f (x : y : ys) = x\n", \ds -> case ds of
      [HsFunBind _ [HsMatch _ _ [PInfix _ (PVar _ _) [":"]
        (PInfix _ (PVar _ _) [":"] (PVar _ _))] _]] -> True
      _ -> False)
  , ("unary minus is not a section", "f x = (-x)\n", \ds -> case ds of
      [HsFunBind _ [HsMatch _ _ [_]
        (HsUnRhs (HsNegApp _ (HsVar _ ["x"])) _)]] -> True
      _ -> False)
  , ("nullary constructor followed by another argument", "select True x = x\n", \ds -> case ds of
      [HsFunBind _ [HsMatch _ _ [PCon _ ["True"] [], PVar _ "x"] _]] -> True
      _ -> False)
  , ("constructor operands in a cons pattern", "f (Task _ High done : rest) = done\n", \ds -> case ds of
      [HsFunBind _ [HsMatch _ _ [PInfix _
        (PCon _ ["Task"] [PWild _, PCon _ ["High"] [], PVar _ "done"])
        [":"] (PVar _ "rest")] _]] -> True
      _ -> False)
  , ("where after case", "f x = case x of\n  True -> y\n  False -> y\n  where y = 5\n", \ds -> case ds of
      [HsFunBind _ [HsMatch _ _ _ (HsUnRhs (HsCase _ _ [_, _]) [_])]] -> True
      _ -> False)
  , ("where local to a case alternative", "f x = case x of\n  True -> y\n    where y = 5\n  False -> 6\n", \ds -> case ds of
      [HsFunBind _ [HsMatch _ _ _ (HsUnRhs (HsCase _ _
        [HsAlt _ _ (HsUnRhs _ [_]) _, _]) [])]] -> True
      _ -> False)
  ]

runStructural :: [(String, String, [HsDecl] -> Bool)] -> [String]
runStructural [] = []
runStructural ((name, src, predicate) : rest) = case frontend src of
  Left err -> (name ++ ": " ++ err) : runStructural rest
  Right ds -> if predicate ds then runStructural rest
    else (name ++ ": unexpected syntax tree") : runStructural rest

runCases :: [(String, String)] -> [String]
runCases [] = []
runCases ((name, src) : rest) = case frontend src of
  Left err -> (name ++ ": " ++ err) : runCases rest
  Right _ -> runCases rest

frontend :: String -> Either String [HsDecl]
frontend src = case lexSource src of
  Left err -> Left err
  Right toks -> case parseModule toks of
    Left err -> Left err
    Right (HsModule _ _ _ _ ds) -> resolveFixities ds

rejected :: String -> Bool
rejected src = case lexSource src of
  Left _ -> True
  Right toks -> case parseModule toks of
    Left _ -> True
    Right _ -> False
