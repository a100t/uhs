-- Source-unit interfaces. Keep import visibility separate from the global
-- supply of renamer IDs and type variables used by whole-program Core.
module Uhs.Link where

import Uhs.Ast
import Uhs.SrcLoc
import Uhs.Fixity
import Uhs.Ren
import Uhs.Type
import Uhs.Index
import Uhs.Pass (runPass)
import Uhs.Specialize
import Uhs.Runtime (librarySources)

data Export = Export Char String String String [String]
  -- namespace, source spelling, defining name, parent type, record fields
  -- (for a selector, the defining constructor followed by its field order)
data Interface = Interface [Export] Fixities
data Linked = Linked Int S TypeEnv [(String,Interface)] [[HsDecl]] RenTable

emptyLink :: Linked
emptyLink = Linked 0 (S 1000 Vacant initialKinds initialAliases [] (emptyEvidence False))
  (builtinEnv ++ [(ioKey n,scheme) | (n,scheme) <- ioPrimitives]) [] [] []

ioKey :: String -> String
ioKey n = "\0io:" ++ n

unitName :: HsModule -> String
unitName (HsModule _ mn _ _ _) = maybe "Main" id mn

unitImports :: HsModule -> [HsImport]
unitImports (HsModule _ _ _ imports _) = imports

library :: String -> Maybe Interface
library m = case m of
  "Prelude" -> Just (Interface (map builtin public ++ types ++ floatQueries) defaultFixities)
  "Data.Char" -> native ["toLower","toUpper","isSpace","isDigit","isAlpha","isAlphaNum","isUpper","isLower","isHexDigit","digitToInt","intToDigit"] (Export 'v' "isLetter" (ioKey "isAlpha") "" [] : map builtin ["ord","chr"])
  "Data.Word" -> provided ["Word8"]
  "Data.Foldable" -> native ["toList"] (map builtin ["foldr","null","length"])
  "Data.Bits" -> native ["xor"] []
  "Uhs.PrimSystem" -> native ["hostSystem"] []
  "Uhs.PrimFloat" -> native ["double2Float","float2Double","isNaN","isInfinite","isNegativeZero","binaryMantissa","binaryExponent","widenReal","readDoublePrim","readFloatPrim"] []
  "Uhs.PrimRatio" -> Just (Interface [Export 'v' "%" (ioKey "%") "" []] [("%",(7,'l'))])
  "Data.Semigroup" -> provided ["<>"]
  "Uhs.Reflection" -> native ["typeOf","cast"] [Export 't' "Typeable" "Typeable" "" []]
  "Uhs.Exception" -> Just (Interface
    ([Export 't' "Exception" "Exception" "" [],builtin "SomeException",builtin "IOException",Export 'c' "Handler" (ioKey "Handler") "Handler" []] ++
     [Export 'v' n (ioKey n) "Exception" [] | n <- ["toException","fromException","displayException"]] ++
     [Export 'v' n (ioKey n) "" [] | n <- ["catch","throwIO","throw","evaluate","try"]]) [])
  "Uhs.PrimText" -> native ["textPack","textUnpack","textAppend","textConcat","textEmpty","textLength"] [builtin "Text"]
  "Data.Text.Encoding" -> native ["encodeUtf8","decodeUtf8"] []
  "Uhs.PrimBytes" -> Just (Interface (builtin "ByteString" :
    [Export 'v' n (ioKey impl) "" [] | (n,impl) <-
     [("pack","bytesPack"),("unpack","bytesUnpack"),("length","bytesLength"),("empty","bytesEmpty"),
      ("append","bytesAppend"),("concat","bytesConcat"),("hPutStr","hPutBytes"),
      ("take","bytesTake"),("drop","bytesDrop"),("index","bytesIndex"),("readFile","bytesReadFile")]]) [])
  "Uhs.PrimProcess" -> native ["spawnPrim","waitChildPrim","childPipePrim","systemPrim","exitCodePrim",
                               "environmentPrim","executablePrim"] [Export 'v' "getArgs" "hostArgs" "" [],builtin "ProcessHandle"]
  "Uhs.PrimDirectory" -> native ["nowNS","mtimeNS","setMtimeNS","doesFileExist","doesDirectoryExist",
                                 "getFileSize","makeDirPrim","setCurrentDirectory","removeDirectory","removeFile","canonicalizePath","getDirectoryContents","copyFileWithMetadata"] []
  "System.IO.Unsafe" -> native ["unsafePerformIO"] []
  "System.IO.Error" -> native ["ioeGetErrorString","isDoesNotExistError","isPermissionError","isUserError","isEOFError"]
    [Export 'v' "catchIOError" "catch" "" [],builtin "ioError",builtin "userError",builtin "IOError"]
  "Uhs.PrimIO" -> native ["openTextPrim","openBinaryPrim","stdin","stdout","stderr","hPutStr","hPutStrLn",
                         "hPutBuf","hGetBuf","hClose","hFlush","hIsEOF","hIsClosed","hIsOpen","hGetChar","hGetLine","hGetContents","hGetContentsStrict"]
                        [builtin "Handle",builtin "FilePath"]
  "Debug.Trace" -> native ["traceStack"] [builtin "trace"]
  "GHC.Stack" -> native ["callStack","prettyCallStack"] [builtin "CallStack",builtin "HasCallStack"]
  "Data.IORef" -> Just (Interface (Export 'v' "atomicModifyIORef'" (ioKey "atomicModifyStrict") "" [] : map builtin ["IORef","newIORef","readIORef","writeIORef","modifyIORef","modifyIORef'"]) [])
  "GHC.IORef" -> native ["atomicSwapIORef"] [builtin "IORef"]
  "Text.Printf" -> provided ["printf"]
  "Foreign" -> provided (pointer ++ storage ++ ["mallocBytes","mallocArray0","shiftL","Word8","Storable"])
  "Foreign.Ptr" -> provided pointer
  "Foreign.C.String" -> native ["peekCString","newCString"] [builtin "CString"]
  "Uhs.Callback" -> native ["registerStringCallback","releaseStringCallback"] []
  "Foreign.C.Types" -> provided ["CInt","CDouble"]
  "Foreign.Storable" -> provided storage
  "Foreign.Marshal.Alloc" -> provided ["mallocBytes"]
  "Foreign.Marshal.Array" -> provided ["mallocArray0"]
  "Uhs.PrimMonad" -> Just (Interface (actionClass "MonadPlus" ["mzero","mplus"] ++
     [Export 'v' n (ioKey n) "" [] | n <- ["ap","forM","liftA2"]]) [])
  "Control.Monad.Fail" -> Just (Interface [Export 't' "MonadFail" "MonadFail" "" [],Export 'v' "fail" "fail" "MonadFail" []] [])
  "Control.Monad.Trans.Class" -> Just (Interface (actionClass "MonadTrans" ["lift"]) [])
  "Control.Monad.Trans" -> Just (Interface (actionClass "MonadTrans" ["lift"]) [])
  "Uhs.Reader" -> Just (Interface (actionClass "MonadReader" ["ask","asks","reader","local"]) [])
  "Uhs.State" -> Just (Interface (actionClass "MonadState" ["get","put","gets","state","modify","modify'"]) [])
  "Uhs.Writer" -> Just (Interface (actionClass "MonadWriter" ["tell","listen","censor","writer"]) [])
  "Control.Applicative" -> Just (Interface (actionClass "Alternative" ["empty","<|>"] ++
     [Export 't' "Applicative" "Applicative" "" [],Export 'v' "pure" "pure" "Applicative" [],Export 'v' "<*>" "<*>" "Applicative" [],Export 'v' "liftA2" (ioKey "liftA2") "Applicative" [],builtin "<$>"]) [])
  "Control.Concurrent" -> native ["myThreadId","readMVar","tryPutMVar"] (map builtin ("ThreadId":"forkIO":cells ++ queues))
  "Control.Concurrent.MVar" -> native ["readMVar","tryPutMVar"] (map builtin cells)
  "Control.Concurrent.Chan" -> provided queues
  "Data.List" -> provided ["map","filter","foldr","length","reverse","concat","concatMap","head","tail","null","and","or"]
  _ -> Nothing
  where
    provided ns = Just (Interface (map builtin ns) [])
    actionClass cls ns = Export 't' cls cls "" [] : [Export 'v' n (ioKey n) cls [] | n <- ns]
    native ns extras = Just (Interface (extras ++ [Export 'v' n (ioKey n) "" [] | n <- ns]) [])
    pointer = ["Ptr","castPtr","plusPtr"]
    storage = ["Storable","peek","poke","peekElemOff","pokeElemOff","sizeOf","alignment"]
    cells = ["MVar","newMVar","newEmptyMVar","takeMVar","putMVar"]
    queues = ["Chan","newChan","writeChan","readChan"]
    public = [n | (n,_) <- builtinEnv, take 4 n /= "host"]
    types = [Export 't' n n "" [] | (n,_) <- initialKinds]
    builtin n
      | n == "True" || n == "False" = Export 'c' n n "Bool" []
      | n `elem` map fst initialKinds = Export 't' n n "" []
      | otherwise = Export 'v' n n "" []

floatQueries :: [Export]
floatQueries = [Export 'v' n (ioKey n) "RealFloat" [] | n <- ["isNaN","isInfinite","isNegativeZero"]]

inModule :: String -> String -> String
inModule m n = "#" ++ m ++ "." ++ n

typeExports :: String -> HsDecl -> [Export]
typeExports m d = case d of
  HsTypeDecl _ n _ _ -> [ty n]
  HsDataDecl _ _ n _ cs _ -> ty n : map (con n) cs
  HsNewtypeDecl _ _ n _ c _ -> [ty n,con n c]
  HsClassDecl _ _ cls _ sigs -> ty cls :
    [Export 'v' n (classKey m cls n sig) cls [] | HsTypeSig _ ns _ sig <- sigs, n <- ns]
  _ -> []
  where
    ty n = Export 't' n (inModule m n) "" []
    con t (HsConDecl _ c ts) = Export 'c' c (inModule m c) t (positionalLabels ts)
    con t (HsRecConDecl _ c fs) = Export 'c' c (inModule m c) t (map fst fs)

memberOf :: [Export] -> String -> String
memberOf [] _ = ""
memberOf (Export _ _ _ ty fs:rest) n = if n `elem` fs then ty else memberOf rest n

matchesItem :: ImpSub -> Export -> Bool
matchesItem item (Export space name _ parent _) = case item of
  ImpSubName n -> name == n && (space /= 'c' || null parent)
  ImpSubAll n -> (name == n && space == 't') || parent == n
  ImpSubSome n ns -> (name == n && space == 't') || (parent == n && name `elem` ns)

selectImports :: Span -> String -> [Export] -> ImpSpec -> Either String [Export]
selectImports sp m items spec = case spec of
  ImpAll -> Right items
  ImpList wanted -> do
    mapM_ check wanted
    pure (filter (selected wanted) items)
  -- Hiding an absent name is at most a dodgy-import warning in GHC;
  -- packages often do this for compatibility across library releases.
  ImpHiding excluded -> Right (filter (\x -> not (selected excluded x)) items)
  where
    selected set x = any (\i -> matchesItem i x) set
    missing n = Left (show sp ++ ": module " ++ m ++ " does not export '" ++ n ++ "'")
    check (ImpSubSome n ns) = do
      check (ImpSubName n)
      mapM_ (\field -> if any (\(Export _ name _ parent _) -> n == parent && name == field) items
        then Right () else missing field) ns
    check (ImpSubAll n) = check (ImpSubName n)
    check i@(ImpSubName n) = if any (matchesItem i) items then Right () else missing n

data View = View String Bool [Export] Fixities

importView :: [(String,Interface)] -> HsImport -> Either String View
importView known (HsImport sp q m alias spec) =
  case lookup m known `orLibrary` library m of
    Nothing -> Left (show sp ++ ": cannot find module " ++ m)
    Just (Interface items prec) -> do
      let extra = case lookup "Uhs.Base" known of
            Just (Interface base _) | m == "Prelude" -> preludeItems base ++ readNames known
            Just (Interface base _) | m == "Data.List" -> filter (\(Export _ n _ _ _) -> n `elem` listNames || n `elem` listOnly || n == "foldl'") base
            _ -> []
          listNames = ["take","drop","span","find","lookup","zipWith","zipWith3","zip3","zip","unzip","unzip3","repeat","dropWhile","takeWhile","foldr1","foldl1","elem","replicate","any","all","splitAt","init","last","isPrefixOf","iterate","cycle","product","maximumBy","minimumBy","maximum","minimum","lines","unlines","sortBy","partition"]
      names <- selectImports sp m (extra ++ filter (\(Export k _ _ _ _) -> k /= 'd') items) spec
      let visible n = any (\(Export _ name _ _ _) -> name == n) names
      pure (View (maybe m id alias) q names (filter (visible . fst) prec))
  where
    orLibrary Nothing b = b
    orLibrary x _ = x

listOnly :: [String]
listOnly = ["delete","deleteBy","partition","sortBy","sort","sortOn","uncons","foldl1'","transpose","permutations","intersect","nub","nubBy","groupBy","group","unzip4","isSuffixOf","isInfixOf","tails","stripPrefix","intercalate","mapAccumL","findIndex","elemIndex","intersperse","genericSplitAt"]

preludeItems :: [Export] -> [Export]
preludeItems = filter (\(Export _ n _ _ _) -> n /= "renderListInternal" && not (n `elem` listOnly))

readNames :: [(String,Interface)] -> [Export]
readNames known = case lookup "Uhs.Read" known of
  Just (Interface names _) -> [e | e@(Export 'v' _ _ _ _) <- names] ++ [e | e@(Export 't' _ _ _ _) <- names]
  _ -> []

viewItems :: View -> [Export]
viewItems (View prefix q items _) =
  let qualify (Export space n target ty fs) = Export space (prefix ++ "." ++ n) target ty fs
  in (if q then [] else items) ++ map qualify items

-- Preserve both aliases of a diamond import but reject distinct definitions
-- of an unqualified value only when the value is actually used.
importEnv :: [Export] -> Bindings
importEnv items = collect Vacant [] items
  where
    collect _ acc [] = acc
    collect seen acc (Export 'v' n v _ _:rest) = case findName n seen of
      Nothing -> collect (insertName (n,v) seen) ((n,v):acc) rest
      Just old | old == v -> collect seen acc rest
      _ -> collect seen ((n,"\0?" ++ n):acc) rest
    collect seen acc (_:rest) = collect seen acc rest

moduleExports :: String -> [Export] -> [View] -> [HsExport] -> Either String [Export]
moduleExports _ local _ [] = Right local
moduleExports m local views exports = fmap concat (mapM choose exports)
  where
    scope = local ++ [x | View _ False xs _ <- views,x@(Export k n _ _ _) <- xs,
                      not (any (\(Export localK localN _ _ _) -> localK == k && localN == n) local)]
    choose HsExportEmpty = Right []
    choose (HsExportModule sp n)
      | n == m = Right local
      | otherwise = case [xs | View alias False xs _ <- views, alias == n] of
          [] -> Left (show sp ++ ": module is not imported: " ++ n)
          groups -> Right (concat groups)
    choose (HsExportVar sp n) = selectImports sp m scope (ImpList [ImpSubName n])
    choose (HsExportCon sp n children) =
      let sub = case children of
            Nothing -> ImpSubName n
            Just [Nothing] -> ImpSubAll n
            Just ns -> ImpSubSome n [x | Just x <- ns]
      in selectImports sp m scope (ImpList [sub])

-- Paths are read from inferred types after synonym expansion. Follow the
-- same substitutions here (including permutations and tuple aliases).
pathType :: [(String,Alias)] -> [(String,HsType)] -> [String] -> HsType -> HsType
pathType aliases vars active ty = case typeSpine ty [] of
  (HTCon _ n,args) | not (n `elem` active) -> case lookup n aliases of
    Just (Alias params body) | length params == length args ->
      pathType aliases (zip params (map walk args)) (n:active) body
    _ -> descend ty
  _ -> descend ty
  where
    walk = pathType aliases vars active
    descend (HTVar s v) = maybe (HTVar s v) id (lookup v vars)
    descend (HTApp s f a) = HTApp s (walk f) (walk a)
    descend (HTFun s x y) = HTFun s (walk x) (walk y)
    descend (HTList s a) = HTList s (walk a)
    descend (HTTuple s xs) = HTTuple s (map walk xs)
    descend t = t

argumentPath :: String -> HsType -> Maybe String
argumentPath name ty = case ty of
  HTVar _ n | n == name -> Just ""
  HTFun _ a b -> eitherPath 'x' a 'y' b
  HTApp _ a b -> eitherPath 'f' a 'a' b
  HTList _ a -> prependPath 'l' (argumentPath name a)
  HTTuple _ xs -> case [i:p | (i,x) <- zip ['0'..'9'] xs,Just p <- [argumentPath name x]] of
    p:_ -> Just p
    [] -> Nothing
  _ -> Nothing
  where
    prependPath _ Nothing = Nothing
    prependPath c (Just p) = Just (c:p)
    eitherPath l a r b = case argumentPath name a of
      Just path -> Just (l:path)
      Nothing -> prependPath r (argumentPath name b)

linkUnit :: Linked -> HsModule -> Either String Linked
linkUnit (Linked freshId0 (S next sub kinds aliases _ prior) env interfaces groups _) unit@(HsModule _ _ exports imports original) = do
  let modules = [n | HsImport _ _ n _ _ <- imports]
      foreignNames = any (\n -> take 7 n == "Foreign" || take 18 n == "Control.Concurrent" || n `elem` ["Text.Printf","Debug.Trace","Data.IORef"]) modules
  let m = unitName unit
      local = concatMap (typeExports m) original
      explicit = any (\(HsImport _ _ name _ _) -> name == "Prelude") imports
      prelude = if explicit then [] else [HsImport noSpan True "Prelude" Nothing ImpAll]
  views <- phase "MODULE" (mapM (importView interfaces) (imports ++ prelude))
  let baseNames = case lookup "Uhs.Base" interfaces of
        Just (Interface items _) -> items
        _ -> []
      realNames = case lookup "Uhs.Ratio" interfaces of
        Just (Interface items _) -> [e | e@(Export _ n _ _ _) <- items, n `elem` ["Real","toRational","Rational"]]
        _ -> []
      implicit = if explicit then [] else preludeItems baseNames ++ realNames ++ readNames interfaces ++ floatQueries
      imported = concatMap viewItems views
      symbols = [(space:n,target) | Export space n target _ _ <- local ++ imported, space /= 'v']
             ++ [(space:n,target) | Export space n target _ _ <- implicit, space /= 'v']
      shapes = [RecordShape noSpan ("Prelude." ++ owner) n fs | Export 'c' n _ owner fs <- implicit,not (null owner)] ++
                [RecordShape noSpan (prefix ++ "." ++ owner) n fs |
                 view@(View prefix _ _ _) <- views, Export 'c' n _ owner fs <- viewItems view,
                 not (null owner)] ++ concatMap updates views
      -- An exported selector permits updates even when the constructor
      -- is abstract. Use its nominal name internally and only accept the
      -- labels imported in this view. Do not expose a construction pattern.
      updates (View prefix qualified items _) =
         let constructors = [c | Export 'c' _ c _ _ <- items]
             fields = [(c,n,owner,fs) | Export 'v' n _ owner (c:fs) <- items,not (c `elem` constructors)]
         in [UpdateShape p (fieldPrefix c ++ owner) c fs labels |
               (c,n,owner,fs) <- fields,labels <- [[k | (d,k,_,_) <- fields,c == d]],n == head labels,
               p <- (if qualified then [] else [""]) ++ [prefix ++ "."]]
      prec = concat [p | View _ False _ p <- views]
      qualifiedPrec = [(prefix ++ "." ++ op,f) | View prefix _ _ p <- views,(op,f) <- p]
      hidden = if explicit then [(n,"\0!" ++ n) | (n,_) <- builtinEnv] else []
      inherited = [(n,v) | (_,Interface es _) <- interfaces, Export 'd' n v _ _ <- es] ++
                  [("\0showList",v) | Export 'v' "renderListInternal" v _ _ <- baseNames]
      -- Use the defining declarations, not the visible constructors: a
      -- selective import of Just does not make it an exhaustive pattern.
      sole (HsDataDecl _ _ _ _ [con] _) = [conName con]
      sole (HsNewtypeDecl _ _ _ _ con _) = [conName con]
      sole _ = []
      conName (HsConDecl _ n _) = n
      conName (HsRecConDecl _ n _) = n
      singles = map (inModule m) (concatMap sole original) ++ concatMap (concatMap sole) groups
  ds <- phase "TYPE" (expandInstances m symbols (importedClasses groups) inherited original)
  fixed <- phase "FIXITY" (resolveIn True (symbols ++ [('u':n,n) | n <- singles]) shapes (qualifiedPrec ++ prec) ds)
  let stacks = [(n,"@stack:" ++ n) | HsTypeSig _ ns (Just (HsContext [HTCon _ "HasCallStack"])) _ <- fixed,
                any (\(Export _ name _ _ _) -> name == "HasCallStack") imported,n <- ns]
      -- All constrained functions, including result-directed methods, use
      -- the same path into the expanded signature. No arity special cases.
      classes = [(parent,k) | Export 'v' _ k parent _ <- local ++ imported ++ implicit,isClassMethod k]
      pathAliases = [(n,Alias params body) | HsTypeDecl _ n params body <- fixed] ++ aliases
      pathFor a ty = argumentPath a (pathType pathAliases [] [] ty)
      actionFamily cls = if cls `elem` actionClasses then [cls] else
        [classFamily key | (parent,key) <- classes,take 10 key == "\0class:hk:",cls == parent]
      component _ (HTCon _ "HasCallStack") = ["@stk:"]
      component ty (HTApp _ (HTCon _ cls) (HTVar _ a)) = case pathFor a ty of
        Nothing -> []
        Just path -> case lookup cls (("Num","@num:"):valueConstraints) of
          Just marker -> [marker ++ path]
          Nothing -> case actionFamily cls of
            family:_ -> ["@act:" ++ path ++ ":" ++ family]
            [] | cls == "Typeable" -> ["@cls:" ++ path ++ ":@type:"]
               | otherwise -> take 1 ["@cls:" ++ path ++ ":" ++ classFamily k | (parent,k) <- classes,cls == parent]
      component _ _ = []
      components ty [] = []
      components ty [c] = component ty c
      components ty (c:cs) = ["@ctx:" ++ first ++ "|" ++ rest | first <- component ty c,rest <- components ty cs]
      standard = [(n,family) | HsTypeSig _ ns (Just (HsContext cs)) ty <- fixed,family <- components ty cs,
                  family /= "@stk:",n <- ns]
      constraints = stacks ++ standard
      asFunction (HsPatBind sp (PVar _ n) rhs) | n `elem` map fst constraints = HsFunBind sp [HsMatch sp n [] rhs]
      asFunction decl = decl
      nameEnv = importEnv local ++ importEnv imported ++ importEnv implicit ++ hidden
      base = (if foreignNames then foreignEnv else []) ++ env
      collections = if any (\n -> n == "Data.Set" || take 8 n == "Data.Map" || take 11 n == "Data.IntMap" || n == "Data.Foldable") modules || any usesFoldable constraints then foldableEnv else []
      usesFoldable (_,tag) = containsFold tag
      containsFold [] = False
      containsFold s@(_:xs) = take 5 s == "@fld:" || containsFold xs
      renameWith extra = renameUnit freshId0 m ([(n,tag) | (n,tag) <- extra,take 7 n == "\0local:"] ++ nameEnv)
                         (extra ++ constraints) (map asFunction fixed)
      numeric = any (\(_,tag) -> take 5 tag == "@num:") constraints || any hasNum fixed
      hasNum (HsTypeSig _ _ (Just (HsContext cs)) _) = not (null [v | HTApp _ (HTCon _ "Num") (HTVar _ v) <- cs])
      hasNum _ = False
      preferNumeric = foreignNames || "Data.Ratio" `elem` modules || any needsNumeric ds || numeric
      -- Newly inferred evidence must be visible to callers in the same
      -- unit. Iterate to a fixed point; each non-final pass marks at least
      -- one previously unqualified binder, and starts from the same IDs.
      inferPass previous = do
        (decls,bindings,names,limit) <- phase "RENAME" (renameWith previous)
        let infer extra ev = runPass (inferUnit (collections ++ extra ++ base) decls (lookup "main" bindings))
                               (S next sub kinds aliases names (ev { localInts = localInts prior }))
            overloaded = infer overloadedEnv (emptyEvidence True)
            checked = if preferNumeric then overloaded else case infer [] (emptyEvidence False) of
              Right result -> Right result
              Left err -> case overloaded of
                Right result -> Right result
                Left _ -> Left err
        ((bs,_),st) <- phase "TYPE" checked
        let req = actionRequirements st
            inferOne scheme = case inferredAction req scheme of
              Just tag -> Just tag
              Nothing -> if numeric then numericFamily scheme else Nothing
            equations = indexNames [(n,()) | HsFunBind _ (HsMatch _ n (_:_) _:_) <- decls]
            schemes = indexNames bs
            added = localContexts (evidenceOf st) ++ (if not numeric && null req then [] else [(source,tag) | (source,key) <- bindings,
                       not (isQualifiedFunction key),Just _ <- [findName key equations],
                       Just scheme <- [findName key schemes],Just tag <- [inferOne scheme]])
        if null added then Right (decls,bindings,names,limit,bs,st)
          else inferPass (added ++ filter (\(n,_) -> not (n `elem` map fst added)) previous)
  (renamed,own,table,end,introduced,state) <- inferPass []
  let selector n = case [c:fs | Export 'c' _ c _ fs <- local,n `elem` fs] of
        layout:_ -> layout
        [] -> []
      values = [Export 'v' n v (memberOf local n) (selector n) | (n,v) <- own, take 1 n /= "\0"]
      methods = [Export 'd' n v "" [] | (n,v) <- own, take 6 n == "\0dict:"] ++
                [Export 'd' ("\0base:" ++ n) v "" [] | m == "Uhs.Base",(n,v) <- own,n `elem` ["sum","product"]] ++
                [Export 'd' ('\0':n) v "" [] | m == "Uhs.Read",(n,v) <- own,n `elem` ["bigLiteral","integerRange"]] ++
                [Export 'd' (dictionaryKey method (inModule m typ)) v "" [] |
                   (modname,typ) <- [("Control.Monad.Reader","ReaderT"),("Control.Monad.State","State"),
                                     ("Control.Monad.State.Strict","State"),("Control.Monad.Writer","WriterT")],
                   modname == m,(n,v) <- own,take 4 n == "eff_",method <- [drop 4 n]] ++
                [Export 'd' (dictionaryKey n (inModule m typ)) v "" [] | (modname,typ) <- [("Data.Set","Set"),("Data.Map.Internal","Map")],
                  m == modname,(n,v) <- own,n `elem` ["null","size","elems","union","empty"]] ++
                [Export 'd' (dictionaryKey n "Rational") v "" [] | m == "Uhs.Ratio",(n,v) <- own, take 5 n == "ratio"]
  let exportViews = if explicit then views else views ++ [View "Prelude" False xs [] | View "Prelude" True xs _ <- views]
  exposed <- phase "MODULE" (moduleExports m (local ++ values) exportViews exports)
  let iface = Interface (exposed ++ methods) (collectFixities ds ++ prec)
  let methodKeys = [n | (n,_) <- introduced ++ env, isClassMethod n]
  final <- phase "TYPE" (specializeUses m methodKeys (own ++ inherited) state renamed)
  pure (Linked end state (introduced ++ env) ((m,iface):interfaces) (final:groups) table)
  where
    needsNumeric (HsTypeSig _ _ _ ty) = numericType ty
    needsNumeric _ = False
    numericType (HTCon _ n) = n == "Float" || n == "Integer"
    numericType (HTFun _ a b) = numericType a || numericType b
    numericType (HTApp _ a b) = numericType a || numericType b
    numericType (HTList _ a) = numericType a
    numericType (HTTuple _ ts) = any numericType ts
    numericType _ = False

phase :: String -> Either String a -> Either String a
phase label (Left msg) = Left (label ++ " ERROR: " ++ msg)
phase _ (Right x) = Right x

standardSource :: String -> Maybe String
standardSource "Uhs.Read" = Just (unlines
  [ "module Uhs.Read (Read(..),read) where"
  , "import Data.Char (isSpace,isDigit)", "import Uhs.PrimFloat (readDoublePrim,readFloatPrim)"
  , "class Read a where { reads :: String -> [(a,String)] }"
  , "read :: Read a => String -> a"
  , "read s = case [x | (x,t) <- reads s,all isSpace t] of { [x] -> x; [] -> error \"Prelude.read: no parse\"; _ -> error \"Prelude.read: ambiguous parse\" }"
  , "skip = dropWhile isSpace"
  , "value c | c >= '0' && c <= '9' = ord c - 48"
  , "        | c >= 'a' && c <= 'f' = ord c - 87"
  , "        | c >= 'A' && c <= 'F' = ord c - 55"
  , "        | otherwise = 99"
  , "grow :: Integer -> Integer -> Char -> Integer"
  , "grow base n c = n * base + toInteger (value c)"
  , "digits :: Int -> String -> [(Integer,String)]"
  , "digits base str = case span (\\c -> value c < base) str of { ([],_) -> []; (ds,t) -> [(foldl' (grow (toInteger base)) 0 ds,t)] }"
  , "bigLiteral :: String -> Integer", "bigLiteral s = fst (head (unsigned s))"
  , "integerRange :: Integer -> Maybe Integer -> Maybe Integer -> [Integer]"
  , "integerRange x second end = go x where"
  , "  delta = case second of { Nothing -> 1; Just y -> y-x }"
  , "  go n = if past n then [] else n : go (n+delta)"
  , "  past n = case end of { Nothing -> False; Just z -> if delta < 0 then n < z else n > z }"
  , "unsigned ('0':p:xs) | p == 'x' || p == 'X' = digits 16 xs"
  , "                    | p == 'o' || p == 'O' = digits 8 xs"
  , "unsigned xs = digits 10 xs"
  , "number :: String -> [(Integer,String)]"
  , "number s = case skip s of { '-':xs -> [(negate n,t) | (n,t) <- unsigned (skip xs)]; '(':xs -> [(n,t) | (n,r) <- number xs, ')':t <- [skip r]]; xs -> unsigned xs }"
  , "instance Read Integer where { reads = number }"
  , "instance Read Int where { reads s = [(fromInteger n,t) | (n,t) <- number s] }"
  , "decimal str = case skip str of { '-':xs -> [('-':n,t) | (n,t) <- magnitude (skip xs)]; xs -> magnitude xs }"
  , "magnitude s = case span isDigit s of { ([],_) -> []; (ds,rest) -> case rest of { '.':c:cs | isDigit c -> let (fs,t) = span isDigit (c:cs) in expo (ds ++ ('.':fs)) t; _ -> expo ds rest } }"
  , "expo ds rest@(e:xs) | e == 'e' || e == 'E' = let { (sign,t) = case xs of { c:cs | c == '+' || c == '-' -> ([c],cs); _ -> ([],xs) }; (es,r) = span isDigit t } in if null es then [(ds,rest)] else [(ds ++ [e] ++ sign ++ es,r)]"
  , "expo ds rest = [(ds,rest)]"
  , "instance Read Double where { reads s = [(readDoublePrim n,t) | (n,t) <- decimal s] }"
  , "instance Read Float where { reads s = [(readFloatPrim n,t) | (n,t) <- decimal s] }"
  , "instance Read Bool where { reads s = case skip s of { 'T':'r':'u':'e':xs -> [(True,xs)]; 'F':'a':'l':'s':'e':xs -> [(False,xs)]; _ -> [] } }"
  , "instance Read String where { reads s = case skip s of { '\"':xs -> quoted [] xs; _ -> [] } }"
  , "quoted acc [] = []"
  , "quoted acc ('\"':xs) = [(reverse acc,xs)]"
  , "quoted acc ('\\\\':'&':xs) = quoted acc xs"
  , "quoted acc ('\\\\':c:xs) = case lookup c (zip \"abfnrtv\\\\\\\"'\" \"\\a\\b\\f\\n\\r\\t\\v\\\\\\\"'\") of"
  , "  Just ch -> quoted (ch:acc) xs"
  , "  Nothing -> case digits 10 (c:xs) of { [(n,r)] -> if n <= 1114111 then quoted (chr (fromInteger n):acc) r else []; _ -> [] }"
  , "quoted acc (c:xs) = quoted (c:acc) xs"
  , "instance (Read a,Read b) => Read (a,b) where"
  , "  reads s = [((x,y),t) | '(':p <- [skip s], (x,q) <- reads p, ',':r <- [skip q], (y,u) <- reads r, ')':t <- [skip u]]"
  , "instance (Read a,Read b,Read c) => Read (a,b,c) where"
  , "  reads s = [((x,y,z),t) | '(':p <- [skip s], (x,q) <- reads p, ',':r <- [skip q], (y,u) <- reads r, ',':v <- [skip u], (z,w) <- reads v, ')':t <- [skip w]]" ])
standardSource "Data.ByteString" = Just (unlines
  [ "module Data.ByteString (ByteString,pack,unpack,empty,null,length,take,drop,head,tail,init,index,singleton,append,concat,hPutStr,readFile) where"
  , "import qualified Uhs.PrimBytes as B"
  , "pack = B.pack", "unpack = B.unpack", "length = B.length", "null b = B.length b == 0"
  , "empty = B.empty", "take = B.take", "drop = B.drop"
  , "tail b = if null b then error \"ByteString.tail: empty\" else drop 1 b"
  , "index = B.index", "head b = B.index b 0", "singleton b = B.pack [b]"
  , "init b = if null b then error \"ByteString.init: empty\" else take (length b - 1) b"
  , "append = B.append", "concat = B.concat", "hPutStr = B.hPutStr", "readFile = B.readFile" ])
standardSource "Data.ByteString.Char8" = Just (unlines
  [ "module Data.ByteString.Char8 (ByteString,pack,unpack,empty,null,length,take,drop,head,tail,init,index,singleton,append,concat,hPutStr,readFile,snoc,span,all,foldl) where"
  , "import Prelude hiding (null,length,take,drop,head,tail,init,concat,span,all,foldl)", "import qualified Prelude as P"
  , "import Data.ByteString hiding (pack,unpack,head,index,singleton)", "import qualified Data.ByteString as B"
  , "head b = chr (B.head b)", "singleton c = B.singleton (ord c)", "index b i = chr (B.index b i)"
  , "pack s = B.pack (map ord s)", "unpack b = map chr (B.unpack b)"
  , "snoc b c = B.append b (pack [c])", "all p b = P.all p (unpack b)"
  , "span p b = let n = P.length (takeWhile p (unpack b)) in (B.take n b,B.drop n b)"
  , "foldl f z b = P.foldl f z (unpack b)" ])
-- Builders compose lazy lists of packed chunks. The final concatenation
-- copies each byte once instead of repeatedly rebuilding the whole prefix.
standardSource "Data.Text.Lazy.Builder" = Just (unlines
  [ "module Data.Text.Lazy.Builder (Builder,fromString,fromText,singleton,toLazyText) where"
  , "import qualified Data.Text as T", "import qualified Data.Text.Lazy as L"
  , "type Builder = [T.Text]"
  , "fromString s = [T.pack s]", "singleton c = [T.singleton c]"
  , "fromText :: T.Text -> Builder", "fromText t = [t]"
  , "toLazyText = L.fromChunks" ])
standardSource "Data.Text.Lazy" = Just (unlines
  [ "module Data.Text.Lazy (Text,fromChunks,toChunks,fromStrict,toStrict,pack,unpack) where"
  , "import qualified Data.Text as T"
  , "newtype Text = Chunks [T.Text]"
  , "fromChunks = Chunks", "toChunks (Chunks chunks) = chunks"
  , "fromStrict x = Chunks [x]", "toStrict (Chunks chunks) = T.concat chunks"
  , "pack s = fromStrict (T.pack s)", "unpack x = T.unpack (toStrict x)" ])
standardSource "Data.Text" = Just (unlines
  [ "module Data.Text (Text,pack,unpack,empty,singleton,append,concat,cons,snoc,length,null,map,reverse,toLower,toUpper,intercalate) where"
  , "import Uhs.PrimText"
  , "import qualified Data.Char as Char"
  , "pack = textPack", "unpack = textUnpack", "empty = textEmpty"
  , "length = textLength", "null t = textLength t == 0"
  , "singleton c = textPack [c]", "append = textAppend", "concat = textConcat"
  , "cons c t = textAppend (singleton c) t", "snoc t c = textAppend t (singleton c)"
  , "map f t = textPack (Prelude.map f (textUnpack t))"
  , "reverse t = textPack (Prelude.reverse (textUnpack t))"
  , "intercalate sep ts = concat (between ts) where { between [] = []; between [x] = [x]; between (x:xs) = x : sep : between xs }"
  , "toLower = map Char.toLower", "toUpper = map Char.toUpper" ])
standardSource "Data.Text.IO" = Just (unlines
  [ "module Data.Text.IO where"
  , "import qualified Data.Text as T", "import qualified System.IO as IO"
  , "putStr t = Prelude.putStr (T.unpack t)", "putStrLn t = Prelude.putStrLn (T.unpack t)"
  , "hPutStr h t = IO.hPutStr h (T.unpack t)", "hPutStrLn h t = IO.hPutStrLn h (T.unpack t)"
  , "readFile p = fmap T.pack (IO.readFile' p)", "writeFile p t = IO.writeFile p (T.unpack t)"
  , "appendFile p t = IO.appendFile p (T.unpack t)"
  , "hGetLine h = fmap T.pack (IO.hGetLine h)", "hGetContents h = fmap T.pack (IO.hGetContents' h)" ])
standardSource "Data.Monoid" = Just (unlines
  [ "module Data.Monoid (mempty,mappend,mconcat,(<>),Endo(..),Any(..),All(..),Alt(..)) where"
  , "import Control.Applicative"
  , "import Control.Monad (MonadPlus(..))"
  , "newtype Alt f a = Alt { getAlt :: f a }"
  , "instance Functor f => Functor (Alt f) where { fmap f a = Alt (fmap f (getAlt a)) }"
  , "instance Applicative f => Applicative (Alt f) where { pure a = Alt (pure a); f <*> x = Alt (getAlt f <*> getAlt x) }"
  , "instance Monad f => Monad (Alt f) where { x >>= k = Alt (getAlt x >>= (getAlt . k)) }"
  , "instance Alternative f => Alternative (Alt f) where { empty = Alt empty; a <|> b = Alt (getAlt a <|> getAlt b) }"
  , "instance MonadPlus f => MonadPlus (Alt f)"
  , "instance Alternative f => Semigroup (Alt f a) where { a <> b = Alt (getAlt a <|> getAlt b) }"
  , "instance Alternative f => Monoid (Alt f a) where { mempty = Alt empty }"
  , "newtype Endo a = Endo { appEndo :: a -> a }"
  , "instance Semigroup (Endo a) where { Endo f <> Endo g = Endo (f . g) }"
  , "instance Monoid (Endo a) where { mempty = Endo id }"
  , "newtype Any = Any { getAny :: Bool } deriving (Eq,Ord,Show)"
  , "instance Semigroup Any where { x <> y = Any (getAny x || getAny y) }"
  , "instance Monoid Any where { mempty = Any False }"
  , "newtype All = All { getAll :: Bool } deriving (Eq,Ord,Show)"
  , "instance Semigroup All where { x <> y = All (getAll x && getAll y) }"
  , "instance Monoid All where { mempty = All True }" ])
standardSource "Data.Typeable" = Just (unlines
  [ "module Data.Typeable (Typeable,TypeRep,typeOf,cast) where"
  , "import Uhs.Reflection"
  , "data TypeRep = TypeRep String String"
  , "instance Show TypeRep where { show (TypeRep key label) = label }" ])
standardSource "Control.Exception" = Just (unlines
  [ "module Control.Exception (Exception(..),SomeException,IOException,ErrorCall(..),Handler(Handler),catches,catch,throwIO,throw,evaluate,try,finally,onException,bracket,bracket_) where"
  , "import Prelude hiding (catch)"
  , "import Uhs.Exception"
  , "data ErrorCall = ErrorCall String"
  , "instance Show ErrorCall where { show (ErrorCall msg) = msg }"
  , "instance Exception ErrorCall"
  , "data Handler a = HandleSome (SomeException -> Maybe (IO a))"
  , "dispatch [] e = throwIO (e :: SomeException)"
  , "dispatch (HandleSome handle:rest) e = maybe (dispatch rest e) id (handle e)"
  , "catches action handlers = catch action (dispatch handlers)"
  , "onException action cleanup = catch action (\\e -> cleanup >> throwIO (e :: SomeException))"
  , "finally action cleanup = onException action cleanup >>= (\\v -> cleanup >> return v)"
  , "bracket acquire release use = acquire >>= (\\r -> finally (use r) (release r))"
  , "bracket_ acquire release action = acquire >> finally action release" ])
-- Binary scaling is exact for finite Double values. For decimal, reuse
-- the runtime's shortest round-trip digit sequence and exponent.
standardSource "GHC.Float" = Just (unlines
  [ "module GHC.Float (double2Float,float2Double,isNaN,isInfinite,isNegativeZero,floatToDigits) where"
  , "import Uhs.PrimFloat"
  , "floatToDigits :: RealFloat a => Int -> a -> ([Int],Int)"
  , "floatToDigits base x"
  , "  | isNaN x || isInfinite x || x < 0 = error \"floatToDigits: invalid value\""
  , "  | x == 0 = ([0],0)"
  , "  | base == 10 = decimal (show x)"
  , "  | base == 2 = normalize (widenReal x) 0"
  , "  | otherwise = error \"floatToDigits: expected binary or decimal radix\""
  , "normalize :: Double -> Int -> ([Int],Int)"
  , "normalize x e | x >= 1.0 = normalize (x / 2.0) (e+1)"
  , "              | x < 0.5 = normalize (x * 2.0) (e-1)"
  , "              | otherwise = (bits x,e)"
  , "bits :: Double -> [Int]", "bits x | x == 0.0 = []"
  , "       | x >= 0.5 = 1 : bits (2.0*x-1.0)"
  , "       | otherwise = 0 : bits (2.0*x)"
  , "digit c = ord c - ord '0'"
  , "exponentOf ('-':ds) = negate (exponentOf ds)"
  , "exponentOf ds = foldl (\\n c -> n*10 + digit c) 0 ds"
  , "decimal str = let { (mant,exp) = break (=='e') str; (whole,frac) = break (=='.') mant; raw = whole ++ drop 1 frac; (zeros,rest) = span (=='0') raw } in (map digit (reverse (dropWhile (=='0') (reverse rest))),length whole - length zeros + exponentOf (drop 1 exp))" ])
standardSource "Numeric" = Just (unlines
  [ "module Numeric (showIntAtBase,showHex,showOct,showInt,floatToDigits) where"
  , "import Data.Char (intToDigit)", "import GHC.Float (floatToDigits)"
  , "showIntAtBase :: Int -> (Int -> Char) -> Int -> ShowS"
  , "showIntAtBase base digit n rest"
  , "  | base <= 1 || n < 0 = error \"showIntAtBase: invalid argument\""
  , "  | otherwise = emit n rest"
  , "  where emit x s = let { (q,r) = quotRem x base; suffix = digit r : s } in if q == 0 then suffix else emit q suffix"
  , "showHex = showIntAtBase 16 intToDigit", "showOct = showIntAtBase 8 intToDigit"
  , "showInt :: Int -> ShowS", "showInt = shows" ])
standardSource "Data.Ratio" = Just (unlines
  [ "module Data.Ratio (Ratio,Rational,(%),numerator,denominator) where", "import Uhs.Ratio", "import Uhs.PrimRatio" ])
-- The quotation API is ordinary checked source. Q delays effects and
-- failures until runQ; quotation functions construct inspectable syntax.
standardSource "Language.Haskell.TH.Syntax" = Just (unlines
  [ "module Language.Haskell.TH.Syntax (Q,runQ,runIO,Lift(..),Lit(..),Exp(..),Pat(..),Type(..),Dec(..),Name,mkName,nameBase) where"
  , "import Data.Ratio"
  , "newtype Q a = Q (IO a)"
  , "runQ :: Q a -> IO a", "runQ (Q io) = io"
  , "runIO :: IO a -> Q a", "runIO = Q"
  , "instance Functor Q where { fmap f (Q a) = Q (fmap f a) }"
  , "instance Applicative Q where { pure x = Q (return x); Q f <*> Q a = Q (f <*> a) }"
  , "instance Monad Q where { Q a >>= k = Q (a >>= (runQ . k)) }"
  , "instance MonadFail Q where { fail msg = Q (ioError (userError msg)) }"
  , "newtype Name = Name String deriving Eq", "mkName = Name", "nameBase (Name n) = reverse (takeWhile (/='.') (reverse n))"
  , "instance Show Name where { show (Name s) = s }"
  , "data Lit = IntegerL Integer | RationalL Rational | CharL Char | StringL String deriving Eq"
  , "instance Show Lit where"
  , "  showsPrec p l s = let str = renderLit l in if p > 10 then \"(\" ++ str ++ \")\" ++ s else str ++ s"
  , "renderLit (IntegerL i) = \"IntegerL \" ++ showsPrec 11 i \"\""
  , "renderLit (RationalL q) = \"RationalL (\" ++ show q ++ \")\""
  , "renderLit (CharL c) = \"CharL \" ++ show c"
  , "renderLit (StringL s) = \"StringL \" ++ show s"
  , "data Exp = LitE Lit | VarE Name | ConE Name | AppE Exp Exp | SigE Exp Type deriving (Eq,Show)"
  , "data Pat = LitP Lit | VarP Name | WildP deriving (Eq,Show)"
  , "data Type = ConT Name | VarT Name | AppT Type Type | ArrowT | ListT deriving (Eq,Show)"
  , "data Dec = SigD Name Type deriving (Eq,Show)"
  , "class Lift a where { lift :: a -> Q Exp }"
  , "instance Lift Double where { lift d = return (LitE (RationalL (toRational d))) }"
  , "instance Lift Float where { lift d = return (LitE (RationalL (toRational d))) }"
  , "instance Lift Int where { lift i = return (LitE (IntegerL (toInteger i))) }"
  , "instance Lift Integer where { lift i = return (LitE (IntegerL i)) }"
  , "instance Lift Char where { lift c = return (LitE (CharL c)) }"
  , "instance Lift String where { lift s = return (LitE (StringL s)) }" ])
standardSource "Language.Haskell.TH.Quote" = Just (unlines
  [ "module Language.Haskell.TH.Quote (QuasiQuoter(..)) where"
  , "import Language.Haskell.TH.Syntax"
  , "data QuasiQuoter = QuasiQuoter { quoteExp :: String -> Q Exp, quotePat :: String -> Q Pat, quoteType :: String -> Q Type, quoteDec :: String -> Q [Dec] }" ])
standardSource "Data.Functor.Identity" = Just (unlines
  [ "module Data.Functor.Identity (Identity(..)) where"
  , "newtype Identity a = Identity { runIdentity :: a } deriving (Eq,Ord)"
  , "instance Functor Identity where { fmap f x = Identity (f (runIdentity x)) }"
  , "instance Applicative Identity where { pure = Identity; f <*> x = Identity (runIdentity f (runIdentity x)) }"
  , "instance Monad Identity where { x >>= f = f (runIdentity x) }" ])
standardSource "Control.Monad.Identity" = Just (unlines
  [ "module Control.Monad.Identity (Identity(..)) where", "import Data.Functor.Identity" ])
standardSource "Control.Arrow" = Just (unlines
  [ "module Control.Arrow (first,second,(***),(&&&),(>>>),(<<<),arr) where"
  , "first f (a,b) = (f a,b)", "second f (a,b) = (a,f b)"
  , "infixr 3 ***", "f *** g = \\(a,b) -> (f a,g b)"
  , "infixr 3 &&&", "f &&& g = \\x -> (f x,g x)"
  , "infixr 1 >>>, <<<", "f >>> g = g . f", "f <<< g = f . g", "arr f = f" ])
standardSource "Uhs.Time" = Just (unlines
  [ "module Uhs.Time where"
  , "import Uhs.PrimDirectory"
  , "import Uhs.Ratio"
  , "newtype Day = ModifiedJulianDay Int deriving (Eq,Ord)"
  , "newtype DiffTime = Picoseconds Int deriving (Eq,Ord)"
  , "instance Real DiffTime where { toRational (Picoseconds ps) = ratioOf ps 1000000000000 }"
  , "data UTCTime = UTCTime { utctDay :: Day, utctDayTime :: DiffTime } deriving (Eq,Ord)"
  , "secondsToDiffTime n = Picoseconds (n * 1000000000000)"
  , "diffTimeToPicoseconds (Picoseconds n) = n"
  , "picosecondsToDiffTime = Picoseconds"
  , "data NominalDiffTime = Seconds Int Int"
  , "diffUTCTime (UTCTime (ModifiedJulianDay x) (Picoseconds a)) (UTCTime (ModifiedJulianDay y) (Picoseconds b)) = let { d = a-b; s = (x-y)*86400 + div d 1000000000000 } in Seconds s (mod d 1000000000000)"
  , "digits f = if f == 0 then \"\" else \".\" ++ reverse (dropWhile (=='0') (take 12 (reverse (show f) ++ repeat '0')))"
  , "instance Show NominalDiffTime where"
  , "  show (Seconds s f) = if s >= 0 || f == 0 then show s ++ digits f ++ \"s\" else \"-\" ++ show (negate (s+1)) ++ digits (1000000000000-f) ++ \"s\""
  , "fromUnixNS n = UTCTime (ModifiedJulianDay (40587 + div n 86400000000000)) (Picoseconds (mod n 86400000000000 * 1000))"
  , "toUnixNS (UTCTime (ModifiedJulianDay day) (Picoseconds ps)) = (day - 40587) * 86400000000000 + div ps 1000"
  , "getCurrentTime = fmap fromUnixNS (nowNS ())" ])
standardSource "Data.Time" = Just (unlines
  [ "module Data.Time (Day(..),UTCTime(..),DiffTime,NominalDiffTime,diffUTCTime,getCurrentTime,secondsToDiffTime,picosecondsToDiffTime,diffTimeToPicoseconds) where"
  , "import Uhs.Time" ])
standardSource "Data.Time.Clock" = Just (unlines
  [ "module Data.Time.Clock (UTCTime(..),DiffTime,NominalDiffTime,diffUTCTime,getCurrentTime,secondsToDiffTime,picosecondsToDiffTime,diffTimeToPicoseconds) where"
  , "import Uhs.Time" ])
standardSource "System.Cmd" = Just "module System.Cmd (system) where\nimport System.Process (system)\n"
standardSource "System.Directory" = Just (unlines
  [ "module System.Directory (doesFileExist,doesDirectoryExist,getFileSize,removeFile,removeDirectory,getDirectoryContents,listDirectory,getCurrentDirectory,setCurrentDirectory,canonicalizePath,createDirectoryIfMissing,getModificationTime,setModificationTime,copyFile,copyFileWithMetadata,getHomeDirectory,getTemporaryDirectory) where"
  , "import Uhs.PrimDirectory", "import Uhs.Time"
  , "import System.Environment (lookupEnv)", "import System.Info (os)"
  , "import qualified System.IO as IO", "import qualified Data.ByteString as B"
  , "copyFile from to = do { bytes <- B.readFile from; IO.withBinaryFile to IO.WriteMode (\\h -> B.hPutStr h bytes) }"
  , "firstEnv [] fallback = fallback"
  , "firstEnv (key:keys) fallback = do { value <- lookupEnv key; case value of { Just s | not (null s) -> return s; _ -> firstEnv keys fallback } }"
  , "getHomeDirectory = firstEnv (if os == \"mingw32\" then [\"USERPROFILE\",\"HOME\"] else [\"HOME\"]) (ioError (userError \"no home directory\"))"
  , "getTemporaryDirectory = if os == \"mingw32\" then firstEnv [\"TMP\",\"TEMP\",\"USERPROFILE\",\"SystemRoot\"] getCurrentDirectory else firstEnv [\"TMPDIR\"] (return \"/tmp\")"
  , "getCurrentDirectory = canonicalizePath \".\""
  , "listDirectory path = fmap (filter (\\s -> s /= \".\" && s /= \"..\")) (getDirectoryContents path)"
  , "createDirectoryIfMissing parents path = makeDirPrim path (if parents then 1 else 0)"
  , "getModificationTime path = fmap fromUnixNS (mtimeNS path)"
  , "setModificationTime path t = setMtimeNS path (toUnixNS t)" ])
standardSource "System.Info" = Just (unlines
  [ "module System.Info (os,arch,compilerName) where", "import Uhs.PrimSystem"
  , "os = hostSystem 0", "arch = hostSystem 1", "compilerName = \"uhs\"" ])
standardSource "System.Environment" = Just (unlines
  [ "module System.Environment (getArgs,getEnvironment,getExecutablePath,lookupEnv) where"
  , "import Uhs.PrimProcess"
  , "getEnvironment = fmap (map split . reverse) (environmentPrim ())"
  , "split s = case break (=='=') s of { (k,[]) -> (k,[]); (k,_:v) -> (k,v) }"
  , "lookupEnv name = fmap (lookup name) getEnvironment"
  , "getExecutablePath = executablePrim ()" ])
standardSource "System.Exit" = Just (unlines
  [ "module System.Exit (ExitCode(..),exitWith,exitFailure,exitSuccess) where"
  , "import Uhs.PrimProcess"
  , "data ExitCode = ExitSuccess | ExitFailure Int deriving (Eq,Ord,Show)"
  , "exitWith ExitSuccess = exitCodePrim 0"
  , "exitWith (ExitFailure n) = if n == 0 then ioError (userError \"invalid exit code\") else exitCodePrim n"
  , "exitFailure = exitCodePrim 1", "exitSuccess = exitCodePrim 0" ])
standardSource "System.Process" = Just (unlines
  [ "module System.Process (system,rawSystem,proc,createProcess,waitForProcess,ProcessHandle,CreateProcess(..),CmdSpec(..),StdStream(..)) where"
  , "import Uhs.PrimProcess", "import System.Exit"
  , "data StdStream = Inherit | CreatePipe"
  , "data CmdSpec = RawCommand FilePath [String]"
  , "data CreateProcess = CreateProcess { cmdspec :: CmdSpec, env :: Maybe [(String,String)], std_in :: StdStream, std_out :: StdStream, std_err :: StdStream }"
  , "proc path args = CreateProcess (RawCommand path args) Nothing Inherit Inherit Inherit"
  , "status n = if n == 0 then ExitSuccess else ExitFailure n"
  , "system cmd = fmap status (systemPrim cmd)"
  , "rawSystem path args = spawnPrim (path:args) [] 0 >>= waitForProcess"
  , "waitForProcess p = fmap status (waitChildPrim p)"
  , "bit Inherit n = 0", "bit CreatePipe n = n"
  , "pipeOf p Inherit i = return Nothing", "pipeOf p CreatePipe i = fmap Just (childPipePrim p i)"
  , "entry (k,v) = k ++ \"=\" ++ v"
  , "createProcess (CreateProcess (RawCommand path args) vars inp out err) = do"
  , "  let mask = bit inp 1 + bit out 2 + bit err 4"
  , "  p <- spawnPrim (path:args) (maybe [] (\\xs -> [map entry xs]) vars) mask"
  , "  i <- pipeOf p inp 0", "  o <- pipeOf p out 1", "  e <- pipeOf p err 2"
  , "  return (i,o,e,p)" ])
standardSource "System.IO" = Just (unlines
  [ "module System.IO (Handle,FilePath,IOMode(..),stdin,stdout,stderr,openFile,openBinaryFile,withFile,withBinaryFile,hPutStr,hPutStrLn,hPutChar,hGetChar,hGetLine,hGetContents,hGetContents',hFlush,hClose,hIsClosed,hIsOpen,hIsEOF,hPutBuf,hGetBuf,readFile,readFile',writeFile,appendFile) where"
  , "import Uhs.PrimIO"
  , "import Control.Exception (bracket)"
  , "data IOMode = ReadMode | WriteMode | AppendMode | ReadWriteMode"
  , "modeCode ReadMode = 0", "modeCode WriteMode = 1", "modeCode AppendMode = 2", "modeCode ReadWriteMode = 3"
  , "openFile path mode = openTextPrim path (modeCode mode)"
  , "openBinaryFile path mode = openBinaryPrim path (modeCode mode)"
  , "withFile path mode = bracket (openFile path mode) hClose"
  , "withBinaryFile path mode = bracket (openBinaryFile path mode) hClose"
  , "hPutChar h c = hPutStr h [c]"
  , "hGetContents' h = hGetContentsStrict h"
  , "readFile' path = withFile path ReadMode hGetContents'"
  , "writeFile path s = withFile path WriteMode (\\h -> hPutStr h s)"
  , "appendFile path s = withFile path AppendMode (\\h -> hPutStr h s)" ])
standardSource "Data.Either" = Just (unlines
  [ "module Data.Either (Either(..),either,lefts,rights,partitionEithers,isLeft,isRight,fromLeft,fromRight) where"
  , "import Prelude"
  , "lefts xs = [x | Left x <- xs]", "rights xs = [x | Right x <- xs]"
  , "partitionEithers xs = (lefts xs,rights xs)"
  , "isLeft = either (const True) (const False)", "isRight = not . isLeft"
  , "fromLeft d = either id (const d)", "fromRight d = either (const d) id" ])
standardSource "Data.Maybe" = Just (unlines
  [ "module Data.Maybe (Maybe(..),maybe,fromMaybe,isNothing,isJust,fromJust,maybeToList,listToMaybe,catMaybes,mapMaybe) where"
  , "import Prelude"
  , "fromMaybe z = maybe z id", "isNothing = maybe True (const False)"
  , "isJust = maybe False (const True)"
  , "fromJust = maybe (error \"fromJust: Nothing\") id"
  , "maybeToList = maybe [] (\\x -> [x])"
  , "listToMaybe [] = Nothing", "listToMaybe (x:_) = Just x"
  , "catMaybes xs = concatMap maybeToList xs"
  , "mapMaybe f xs = catMaybes (map f xs)" ])
standardSource name = lookup name librarySources
