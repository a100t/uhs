module RenTests where

import Uhs.Ast
import Uhs.Fixity
import Uhs.Lex
import Uhs.Parse
import Uhs.Ren

main :: IO ()
main = do
  src <- readFile "test/t1.hs"
  let supported = unlines (filter (/= "qops = M.Foo M.+ M.:+") (lines src))
      cases =
        [ ("t1 supported constructs", supported, const (const True))
        , ("top-level recursion", "x = y\ny = x\n", checkRecursion)
        , ("argument shadows top-level", "x = 0\nf x = x\n", checkShadowing)
        , ("function clauses share a name", "f 0 = 0\nf x = x\n", checkClauses)
        , ("let group is recursive", "f = let x = y; y = x in x\n", checkLet)
        , ("where binding", "f x = g x\n  where\n    g y = y\n", checkWhere)
        , ("case pattern scope", "f = case mx of\n  x -> x\n", checkCase)
        , ("generator scope", "f = do\n  x <- mx\n  g x\n", checkGenerator)
        , ("free names remain unresolved", "f = print\n", checkFree)
        ]
      rejected =
        [ ("duplicate top-level", "x = 1\nx = 2\n")
        , ("duplicate function pattern", "f (x, x) = x\n")
        , ("duplicate case pattern", "f (x, x) = case 0 of\n  (y, y) -> x\n")
        ]
  case runCases cases of
    [] -> case runRejected rejected of
      [] -> putStrLn ("renamer tests: " ++ show (length cases + length rejected) ++ " passed")
      errs -> error (unlines errs)
    errs -> error (unlines errs)

frontend :: String -> Either String HsModule
frontend src = case lexSource src of
  Left err -> Left err
  Right toks -> case parseModule toks of
    Left err -> Left err
    Right (HsModule sp mn ex im ds) -> case resolveFixities ds of
      Left err -> Left err
      Right ds' -> Right (HsModule sp mn ex im ds')

runCases :: [(String, String, HsModule -> RenTable -> Bool)] -> [String]
runCases [] = []
runCases ((name, src, predicate) : rest) = case frontend src of
  Left err -> (name ++ ": frontend: " ++ err) : runCases rest
  Right m -> case renameModule m of
    Left err -> (name ++ ": renamer: " ++ err) : runCases rest
    Right (m', tbl) ->
      if predicate m' tbl then runCases rest else (name ++ ": unexpected renamed AST") : runCases rest

runRejected :: [(String, String)] -> [String]
runRejected [] = []
runRejected ((name, src) : rest) = case frontend src of
  Left err -> (name ++ ": frontend: " ++ err) : runRejected rest
  Right m -> case renameModule m of
    Left _ -> runRejected rest
    Right _ -> (name ++ ": duplicate binding was accepted") : runRejected rest

moduleDecls :: HsModule -> [HsDecl]
moduleDecls (HsModule _ _ _ _ ds) = ds

checkRecursion :: HsModule -> RenTable -> Bool
checkRecursion m _ = case moduleDecls m of
  [ HsPatBind _ (PVar _ x) (HsUnRhs (HsVar _ [yRef]) _)
    , HsPatBind _ (PVar _ y) (HsUnRhs (HsVar _ [xRef]) _) ] ->
      x == xRef && y == yRef && x /= y
  _ -> False

checkShadowing :: HsModule -> RenTable -> Bool
checkShadowing m tbl = case moduleDecls m of
  [ HsPatBind _ (PVar _ topX) _
    , HsFunBind _ [HsMatch _ f [PVar _ argX] (HsUnRhs (HsVar _ [useX]) _)] ] ->
      topX /= argX && useX == argX && topX /= f && original topX == "x" && original argX == "x"
  _ -> False
  where
    original v = case lookup v tbl of
      Just info -> nameSource info
      Nothing -> ""

checkClauses :: HsModule -> RenTable -> Bool
checkClauses m _ = case moduleDecls m of
  [ HsFunBind _ [HsMatch _ f1 _ _], HsFunBind _ [HsMatch _ f2 _ _] ] -> f1 == f2
  _ -> False

checkLet :: HsModule -> RenTable -> Bool
checkLet m _ = case moduleDecls m of
  [ HsPatBind _ _ (HsUnRhs (HsLet _ ds (HsVar _ [body])) _) ] -> case ds of
    [ HsPatBind _ (PVar _ x) (HsUnRhs (HsVar _ [yRef]) _)
      , HsPatBind _ (PVar _ y) (HsUnRhs (HsVar _ [xRef]) _) ] ->
        x == body && x == xRef && y == yRef
    _ -> False
  _ -> False

checkWhere :: HsModule -> RenTable -> Bool
checkWhere m _ = case moduleDecls m of
  [ HsFunBind _ [HsMatch _ _ _ (HsUnRhs (HsApp _ (HsVar _ [gRef]) _) [w])] ] -> case w of
    HsFunBind _ [HsMatch _ g _ _] -> g == gRef
    _ -> False
  _ -> False

checkCase :: HsModule -> RenTable -> Bool
checkCase m _ = case moduleDecls m of
  [ HsPatBind _ _ (HsUnRhs (HsCase _ _ [HsAlt _ (PVar _ x) (HsUnRhs (HsVar _ [ref]) _) _]) _) ] -> x == ref
  _ -> False

checkGenerator :: HsModule -> RenTable -> Bool
checkGenerator m _ = case moduleDecls m of
  [ HsPatBind _ _ (HsUnRhs (HsDo _ [HsGenStmt _ (PVar _ x) _, HsExprStmt _ (HsApp _ _ (HsVar _ [ref]))]) _) ] -> x == ref
  _ -> False

checkFree :: HsModule -> RenTable -> Bool
checkFree m _ = case moduleDecls m of
  [HsPatBind _ _ (HsUnRhs (HsVar _ ["print"]) _)] -> True
  _ -> False
