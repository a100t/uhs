module System.Console.GetOpt (getOpt,getOpt',usageInfo,ArgOrder(..),OptDescr(..),ArgDescr(..)) where

import Data.List (intercalate,isPrefixOf)

data ArgOrder a = RequireOrder | Permute | ReturnInOrder (String -> a)
data OptDescr a = Option [Char] [String] (ArgDescr a) String
data ArgDescr a = NoArg a | ReqArg (String -> a) String | OptArg (Maybe String -> a) String

getOpt order opts argv =
  let (values,args,unknown,errors) = getOpt' order opts argv
  in (values,args,errors ++ map (\s -> "unrecognized option `" ++ s ++ "'\n") unknown)

getOpt' order opts argv = scan argv [] [] [] []
  where
    finish rest vs xs us es = case order of
      ReturnInOrder f -> (reverse vs ++ map f rest,reverse xs,reverse us,reverse es)
      _ -> (reverse vs,reverse xs ++ rest,reverse us,reverse es)
    scan [] = finish []
    scan ("--":rest) = finish rest
    scan (('-':'-':arg):rest) =
      let (name,suffix) = break (=='=') arg
          exact = [o | o@(Option _ ns _ _) <- opts,name `elem` ns]
          matches = if null exact then [o | o@(Option _ ns _ _) <- opts,any (isPrefixOf name) ns] else exact
      in decide matches ("--" ++ name) True suffix rest
    scan (('-':c:cs):rest) = decide [o | o@(Option letters _ _ _) <- opts,c `elem` letters] ['-',c] False cs rest
    scan (arg:rest) = case order of
      RequireOrder -> finish (arg:rest)
      Permute -> \vs xs -> scan rest vs (arg:xs)
      ReturnInOrder f -> \vs -> scan rest (f arg:vs)
    decide matches label long suffix rest vs xs us es =
      let more = if long || null suffix then rest else ('-':suffix):rest
          attached = if long then drop 1 suffix else suffix
          add x args = scan args (x:vs) xs us es
          err msg = scan rest vs xs us (msg:es)
          prefix = "option `" ++ label ++ "' "
      in case matches of
        [] -> scan more vs xs ((if long then label ++ suffix else label):us) es
        [Option _ _ spec _] -> case spec of
          NoArg x -> if long && not (null suffix) then err (prefix ++ "doesn't allow an argument\n") else add x more
          OptArg f _ -> add (f (if null suffix then Nothing else Just attached)) rest
          ReqArg f what -> if not (null suffix) then add (f attached) rest else case rest of
            [] -> err (prefix ++ "requires an argument " ++ what ++ "\n")
            x:args -> add (f x) args
        _ -> err (usageInfo (prefix ++ "is ambiguous; could be one of:") matches)

usageInfo header options = unlines (header : map display rows)
  where
    rows = concatMap row options
    row (Option shorts longs spec help) =
      let left = intercalate ", " [('-':c:shortArg spec) | c <- shorts]
          right = intercalate ", " ["--" ++ name ++ longArg spec | name <- longs]
      in case lines help of
        [] -> [(left,right,"")]
        first:more -> (left,right,first) : [("","",line) | line <- more]
    leftWidth = maximum (0:[length x | (x,_,_) <- rows])
    rightWidth = maximum (0:[length y | (_,y,_) <- rows])
    pad n s = s ++ replicate (n-length s) ' '
    display (x,y,help) = "  " ++ pad leftWidth x ++ "  " ++ pad rightWidth y ++ "  " ++ help
    shortArg (NoArg _) = ""
    shortArg (ReqArg _ n) = " " ++ n
    shortArg (OptArg _ n) = "[" ++ n ++ "]"
    longArg (NoArg _) = ""
    longArg (ReqArg _ n) = "=" ++ n
    longArg (OptArg _ n) = "[=" ++ n ++ "]"
