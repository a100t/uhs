module TypeTests where

import Uhs.Ast
import Uhs.Fixity
import Uhs.Lex
import Uhs.Parse
import Uhs.Ren
import Uhs.SrcLoc
import Uhs.Type

main :: IO ()
main = do
  let positives =
        [ ("integer arithmetic", "x = 1 + 2 * 3\n", "x", "Int")
        , ("character literal", "x = 'u'\n", "x", "Char")
        , ("string literal", "x = \"uhs\"\n", "x", "String")
        , ("double arithmetic", "half x = x / 2.0\n", "half", "Double -> Double")
        , ("identity", "identity x = x\n", "identity", "forall a. a -> a")
        , ("polymorphic signature",
           "identity :: a -> a\nidentity x = x\na = identity 1\nb = identity 'b'\n",
           "identity", "forall a. a -> a")
        , ("top-level polymorphism",
           "identity x = x\na = identity 1\nb = identity 'b'\n", "b", "Char")
        , ("let polymorphism",
           "f = let identity x = x in (identity 1, identity 'a')\n", "f", "(Int, Char)")
        , ("higher-order application", "apply f x = f x\n", "apply",
           "forall a b. (a -> b) -> a -> b")
        , ("recursive list function",
           "len xs = case xs of\n  [] -> 0\n  _ : rest -> 1 + len rest\n",
           "len", "forall a. [a] -> Int")
        , ("mutual recursion",
           "even' n = if n == 0 then True else odd' (n - 1)\n\
           \odd' n = if n == 0 then False else even' (n - 1)\n",
           "odd'", "Int -> Bool")
        , ("guards", "absolute x\n  | x < 0 = x - 1\n  | otherwise = x\n",
           "absolute", "Int -> Int")
        , ("where binding", "f x = g x\n  where\n    g y = y + 1\n",
           "f", "Int -> Int")
        , ("lambda and tuple pattern", "swap = \\(x, y) -> (y, x)\n", "swap",
           "forall a b. (a, b) -> (b, a)")
        , ("list patterns",
           "first xs = case xs of\n  [y] -> y\n  [] -> error \"empty\"\n",
           "first", "forall a. [a] -> a")
        , ("as pattern", "f x@(y, z) = (x, y, z)\n", "f",
           "forall a b. (a, b) -> ((a, b), a, b)")
        , ("pattern binding", "[x, y] = [1, 2]\n", "y", "Int")
        , ("right section", "f = (+ 1)\n", "f", "Int -> Int")
        , ("list comprehension", "squares xs = [x * x | x <- xs, x > 0]\n",
           "squares", "[Int] -> [Int]")
        , ("expression annotation", "x = (1 :: Int)\n", "x", "Int")
        , ("type synonym", "type Name = String\nx = (\"uhs\" :: Name)\n", "x", "String")
        , ("data constructors", "data Maybe a = Nothing | Just a\nf = Just 1\n",
           "f", "Maybe Int")
        , ("data patterns", "data Maybe a = Nothing | Just a\n\
                            \fromMaybe d Nothing = d\nfromMaybe _ (Just x) = x\n",
           "fromMaybe", "forall a. a -> Maybe a -> a")
        , ("io do block", "main = do\n  putChar 'x'\n  print \"done\"\n",
           "main", "IO ()")
        , ("integer enumeration", "xs = [1, 3 .. 9]\n", "xs", "[Int]")
        , ("polymorphic comparison", "same x = x == x\n", "same",
           "forall a. a -> Bool")
        ]
      rejected =
        [ ("free name", "f = missing\n", "unbound name")
        , ("occurs check", "f x = x x\n", "occurs check")
        , ("if condition", "f = if 1 then 2 else 3\n", "type mismatch")
        , ("if branches", "f = if True then 2 else 'x'\n", "type mismatch")
        , ("list elements", "f = [1, 'a']\n", "type mismatch")
        , ("expression annotation mismatch", "f = (1 :: Bool)\n", "type mismatch")
        , ("signature too general", "bad :: a -> a\nbad x = x + 1\n", "type mismatch")
        , ("signature mismatch", "bad :: Char\nbad = 1\n", "type mismatch")
        , ("constructor pattern mismatch",
           "data Maybe a = Nothing | Just a\nf = case Just 1 of\n  Just 'a' -> 0\n",
           "type mismatch")
        , ("class context", "f :: Unknown a => a -> a -> Bool\nf x y = True\n",
           "not supported")
        ]
  case runPositive positives ++ runDirect directCases of
    [] -> case runRejected rejected of
      [] -> putStrLn ("type tests: " ++
             show (length positives + length directCases + length rejected) ++ " passed")
      errs -> error (unlines errs)
    errs -> error (unlines errs)

directCases :: [(String, HsExpr, String)]
directCases =
  [ ("AST left section", HsSectionL testSpan (HsIntLit testSpan 1) ["+"], "Int -> Int")
  , ("AST two-operand comparison",
     HsLambda testSpan [PVar testSpan "x", PVar testSpan "y"]
       (HsInfixApp testSpan (HsVar testSpan ["x"]) ["=="] (HsVar testSpan ["y"])),
     "forall a. a -> a -> Bool")
  , ("AST cons pattern",
     HsLambda testSpan [PInfix testSpan (PVar testSpan "x") [":"] (PWild testSpan)]
       (HsVar testSpan ["x"]),
     "forall a. [a] -> a")
  ]

testSpan :: Span
testSpan = Span (Pos 1 1) (Pos 1 1)

runDirect :: [(String, HsExpr, String)] -> [String]
runDirect [] = []
runDirect ((name, expr, expected) : rest) =
  let binding = HsPatBind testSpan (PVar testSpan "f") (HsUnRhs expr [])
      m = HsModule testSpan Nothing [] [] [binding]
  in case inferModule m of
    Left err -> (name ++ ": " ++ err) : runDirect rest
    Right info -> case lookupType "f" info of
      Nothing -> (name ++ ": missing result") : runDirect rest
      Just scheme -> if prettyScheme scheme == expected
        then runDirect rest
        else (name ++ ": expected " ++ expected ++ ", got " ++ prettyScheme scheme) : runDirect rest

analyse :: String -> Either String (HsModule, RenTable, TypeInfo)
analyse src = case lexSource src of
  Left err -> Left err
  Right toks -> case parseModule toks of
    Left err -> Left err
    Right (HsModule sp mn ex im ds) -> case resolveFixities ds of
      Left err -> Left err
      Right ds' -> case renameModule (HsModule sp mn ex im ds') of
        Left err -> Left err
        Right (m, tbl) -> case inferModule m of
          Left err -> Left err
          Right info -> Right (m, tbl, info)

sourceType :: String -> String -> Either String String
sourceType src sourceName = case analyse src of
  Left err -> Left err
  Right (_, tbl, info) -> case internalFor tbl sourceName of
    Just internal -> case lookupType internal info of
      Just scheme -> Right (prettyScheme scheme)
      Nothing -> Left ("no inferred binding for " ++ sourceName)
    Nothing -> Left ("no renamed top-level binding for " ++ sourceName)

internalFor :: RenTable -> String -> Maybe String
internalFor [] _ = Nothing
internalFor ((internal, info) : rest) sourceName =
  if nameSource info == sourceName && isTop (nameScope info)
  then Just internal
  else internalFor rest sourceName
  where
    isTop TopName = True
    isTop LocalName = False

runPositive :: [(String, String, String, String)] -> [String]
runPositive [] = []
runPositive ((name, src, binding, expected) : rest) =
  case sourceType src binding of
    Left err -> (name ++ ": " ++ err) : runPositive rest
    Right actual -> if actual == expected
      then runPositive rest
      else (name ++ ": expected " ++ expected ++ ", got " ++ actual) : runPositive rest

runRejected :: [(String, String, String)] -> [String]
runRejected [] = []
runRejected ((name, src, fragment) : rest) = case analyse src of
  Right _ -> (name ++ ": ill-typed program was accepted") : runRejected rest
  Left err -> if contains fragment err
    then runRejected rest
    else (name ++ ": error does not contain '" ++ fragment ++ "': " ++ err) : runRejected rest

contains :: String -> String -> Bool
contains needle haystack
  | null needle = True
  | otherwise = case haystack of
      [] -> False
      _ -> prefix needle haystack || contains needle (dropOne haystack)
  where
    dropOne [] = []
    dropOne (_ : xs) = xs

prefix :: String -> String -> Bool
prefix [] _ = True
prefix _ [] = False
prefix (x : xs) (y : ys) = x == y && prefix xs ys
