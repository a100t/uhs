-- Resolve constrained operators after the group's substitution is complete.
module Uhs.Specialize where

import Uhs.Ast
import Uhs.Fixity
import Uhs.Index
import Uhs.SrcLoc
import Uhs.Type

methodName :: String -> String -> String
methodName ty method = "\0instance:" ++ ty ++ ":" ++ method

-- Encode the position of the class parameter, not the particular method
-- name. Parsers often determine their instance from the result of a call.
classKey :: String -> String -> String -> HsType -> String
classKey m cls method sig =
  let shape = if actionResult sig then "hk:" else case sig of
        HTFun _ (HTList _ (HTVar _ _)) _ -> "[]:"
        HTFun _ (HTVar _ _) _ -> ""
        HTFun _ _ (HTFun _ (HTVar _ _) _) -> "r2:"
        HTFun _ _ (HTApp _ _ (HTVar _ _)) -> "ra:"
        HTFun _ _ (HTList _ (HTTuple _ [HTVar _ _,_])) -> "rs:"
        HTFun _ _ (HTVar _ _) -> "rv:"
        _ -> ""
  in "\0class:" ++ shape ++ m ++ ":" ++ cls ++ ":" ++ method

actionResult :: HsType -> Bool
actionResult (HTFun _ _ r) = actionResult r
actionResult (HTApp _ (HTVar _ _) _) = True
actionResult _ = False

dictionaryKey :: String -> String -> String
dictionaryKey key ty = "\0dict:" ++ key ++ ":" ++ ty

qualifiedFamily :: String -> String
qualifiedFamily n = takeWhile (/= '\0') (drop 3 n)

-- A class interface retains *all* method signatures, including methods
-- omitted by an explicit import list. The latter still occupy dictionary
-- slots. Defaults are compiled in the defining module with the dictionary
-- as ordinary extra arguments, so private names keep their original scope.
data ClassDef = ClassDef String (Maybe HsContext) [(String,String,HsType)]

importedClasses :: [[HsDecl]] -> [(String,ClassDef)]
importedClasses groups = [(owner key cls,ClassDef param ctx methods) |
  group <- groups, HsClassDecl _ ctx cls [param] ds <- group,
  methods@((_,key,_):_) <- [[(spelling k,k,t) | HsTypeSig _ ns _ t <- ds,k <- ns,isClassMethod k]]]
  where
    owner key cls = "#" ++ takeWhile (/= ':') (classFamily key) ++ "." ++ cls
    spelling k = reverse (takeWhile (/= ':') (reverse k))

expandInstances :: String -> [(String,String)] -> [(String,ClassDef)] -> [(String,String)] -> [HsDecl] -> Either String [HsDecl]
expandInstances m symbols imported inherited original = fmap concat (mapM expand ds)
  where
    qualify n = maybe n id (lookup ('t':n) symbols)
    -- Resolve qualified built-in class heads through the import view before
    -- checking superclass relationships. The method binders remain local.
    ds = map resolveClass original ++ concatMap derivedActions original ++ concatMap (derivedEffects m) original
    resolveClass (HsInstDecl sp ctx (HTApp s (HTCon loc cls) target) methods)
      | qualify cls `elem` ("MonadTrans":actionClasses) =
          HsInstDecl sp ctx (HTApp s (HTCon loc (qualify cls)) target) methods
    resolveClass decl = decl
    signatures cls body = [(n,classKey m cls n sig,sig) | HsTypeSig _ ns _ sig <- body,n <- ns]
    classes = [(qualify cls,ClassDef param ctx (signatures cls body)) | HsClassDecl _ ctx cls [param] body <- ds]
    equationsOf (HsFunBind _ ms) = ms
    equationsOf (HsPatBind s (PVar _ n) rhs) = [HsMatch s n [] rhs]
    equationsOf _ = []
    matches defs n = [x | x@(HsMatch _ method _ _) <- concatMap equationsOf defs, n == method]
    defaultKey k = dictionaryKey k "\0default"
    defaults = [(defaultKey k,defaultKey k) | HsClassDecl _ _ cls _ body <- ds,
                (n,k,_) <- signatures cls body,not (null (matches body n))] ++ inherited
    -- A monadic class takes its receiver from the constructor of the
    -- result, including methods with no value arguments. Check defaults
    -- once with an abstract dictionary in the defining lexical scope.
    expand (HsClassDecl sp ctx@(Just (HsContext cs)) cls [param] body)
      | monadic param cs = do
        let sigs = [sig | sig@(HsTypeSig _ _ _ _) <- body]
            given = Just (HsContext [HTApp sp (HTCon sp cls) (HTVar sp param)])
            helper (n,k,sig) = case matches body n of
              [] -> []
              ms -> [HsTypeSig sp [defaultKey k] given sig,
                     HsFunBind sp [HsMatch s (defaultKey k) ps rhs | HsMatch s _ ps rhs <- ms]]
        if all (\(n,k,sig) -> returns param sig) (signatures cls body)
          then Right (HsClassDecl sp ctx cls [param] sigs : concatMap helper (signatures cls body))
          else Left (show sp ++ ": expected monadic result for class " ++ cls)
    expand (HsClassDecl sp ctx cls [param] body) = do
      case ctx of
        Nothing -> Right ()
        Just (HsContext [HTApp _ (HTCon _ "RealFloat") (HTVar _ a)]) | a == param -> Right ()
        _ -> Left (show sp ++ ": unsupported superclass context")
      let sigs = [sig | sig@(HsTypeSig _ _ _ _) <- body]
          members = signatures cls body
          args = [PVar sp n | (n,_,_) <- members]
          helper (n,k,sig) = case matches body n of
            [] -> []
            ms -> [HsTypeSig sp [defaultKey k] Nothing (foldr (HTFun sp) sig [t | (_,_,t) <- members]),
                   HsFunBind sp [HsMatch s (defaultKey k) (args ++ ps) rhs | HsMatch s _ ps rhs <- ms]]
      mapM_ (validate param) sigs
      pure (HsClassDecl sp ctx cls [param] sigs : concatMap helper members)
    expand (HsClassDecl sp _ _ _ _) = Left (show sp ++ ": unsupported class head")
    expand (HsInstDecl sp ctx@(Just _) (HTApp _ (HTCon _ "Show") target@(HTApp _ _ _)) methods) = do
      (ty,_) <- instanceShape qualify sp "Show" ctx target
      let key n = dictionaryKey n ty
          string = HTCon sp "String"
          fn = HTFun sp
          render = fn target string
          precise = fn (HTCon sp "Int") (fn target (fn string string))
          supplied n = [HsMatch s (key n) ps rhs | HsMatch s _ ps rhs <- matches methods n]
          x = "\0shown"
          def = foldl (HsApp sp) (HsVar sp [key "showsPrec"]) [HsIntLit sp 0,HsVar sp [x],HsStrLit sp ""]
          simple = if null (supplied "show") then [HsMatch sp (key "show") [PVar sp x] (HsUnRhs def [])] else supplied "show"
          declare n sig ms = [HsTypeSig sp [key n] ctx sig,HsFunBind sp ms]
          extra = if null (supplied "showsPrec") then [] else declare "showsPrec" precise (supplied "showsPrec")
      if null methods || any (\(HsMatch _ n _ _) -> not (n `elem` ["show","showsPrec"])) (concatMap equationsOf methods)
        then Left (show sp ++ ": expected show or showsPrec")
        else Right (declare "show" render simple ++ extra)
    expand (HsInstDecl sp Nothing headTy@(HTApp _ (HTCon _ "Enum") target@(HTCon _ t)) methods) = do
      let lower (n,sig) = case matches methods n of
            [] -> Left (show sp ++ ": missing Enum method '" ++ n ++ "'")
            ms -> let k = dictionaryKey n (qualify t)
                  in Right [HsTypeSig sp [k] Nothing sig,HsFunBind sp [HsMatch loc k ps rhs | HsMatch loc _ ps rhs <- ms]]
          int = HTCon sp "Int"
      case [n | HsMatch _ n _ _ <- concatMap equationsOf methods,not (n `elem` ["fromEnum","toEnum"])] of
        n:_ -> Left (show sp ++ ": unsupported Enum method '" ++ n ++ "'")
        [] -> do
          defs <- mapM lower [("fromEnum",HTFun sp target int),("toEnum",HTFun sp int target)]
          pure (HsInstDecl sp Nothing headTy [] : concat defs)
    expand (HsInstDecl sp ctx (HTApp _ (HTCon _ cls) target) methods)
      | cls == "Semigroup" || cls == "Monoid" = do
        t <- actionHead sp ctx target
        let key n = dictionaryKey n (qualify t)
            appendTy = HTFun sp target (HTFun sp target target)
            required = if cls == "Semigroup" then [("<>",appendTy)] else [("mempty",target)]
            optional = if cls == "Semigroup" then [] else [("mappend",appendTy),("mconcat",HTFun sp (HTList sp target) target)]
            lower (n,sig) = case matches methods n of
              [] -> Left (show sp ++ ": missing method '" ++ n ++ "' for " ++ cls)
              ms -> Right [HsTypeSig sp [key n] ctx sig,HsFunBind sp [HsMatch s (key n) ps rhs | HsMatch s _ ps rhs <- ms]]
            bad = [n | HsMatch _ n _ _ <- concatMap equationsOf methods,not (n `elem` map fst (required ++ optional))]
            parents = [c | HsInstDecl _ _ (HTApp _ (HTCon _ "Semigroup") parent) _ <- ds,(HTCon _ c,_) <- [typeSpine parent []]]
        if cls == "Monoid" && not (t `elem` parents) then Left (show sp ++ ": Monoid requires Semigroup for " ++ t) else case bad of
          n:_ -> Left (show sp ++ ": unknown method '" ++ n ++ "' of " ++ cls)
          [] -> fmap concat (mapM lower (required ++ filter (\(n,_) -> not (null (matches methods n))) optional))
    expand (HsInstDecl sp ctx (HTApp _ (HTCon _ cls) target) methods)
      | cls `elem` actionClasses || cls == "MonadTrans" = actionInstance m ds sp cls ctx target methods
    expand d@(HsInstDecl sp ctx (HTApp _ (HTCon _ cls) target) methods) =
      case lookup (qualify cls) (classes ++ imported) of
        Nothing -> case target of
          HTCon _ t | cls == "Exception" && not (any (showsType t) ds) ->
            Left (show sp ++ ": Exception requires a Show instance for " ++ t)
          HTCon _ t | cls `elem` ["Eq","Ord","Show"] -> case qualify t of
            '#':qualified -> instanceMethods (reverse (drop 1 (dropWhile (/= '.') (reverse qualified)))) d
            _ -> instanceMethods m d
          _ -> instanceMethods m d
        Just (ClassDef param (Just (HsContext cs)) sigs) | monadic param cs -> do
          t <- actionHead sp ctx target
          let lower (n,k,sig) = do
                let key = dictionaryKey k (qualify t)
                    full = substitute param target sig
                    user = [HsMatch s key ps rhs | HsMatch s _ ps rhs <- matches methods n]
                defs <- if not (null user) then Right user else case lookup (defaultKey k) defaults of
                  Just def -> Right [HsMatch sp key [] (HsUnRhs (HsVar sp [def]) [])]
                  Nothing -> Left (show sp ++ ": missing method '" ++ n ++ "' of " ++ cls)
                pure [HsTypeSig sp [key] ctx full,HsFunBind sp defs]
          case [n | HsMatch _ n _ _ <- concatMap equationsOf methods,not (n `elem` [u | (u,_,_) <- sigs])] of
            n:_ -> Left (show sp ++ ": unknown method '" ++ n ++ "' of " ++ cls)
            [] -> fmap concat (mapM lower sigs)
        Just (ClassDef param supers sigs) -> do
          (ty,vars) <- instanceShape qualify sp cls ctx target
          case supers of
            Just _ | not (ty `elem` ["Double","Float"]) -> Left (show sp ++ ": " ++ cls ++ " requires RealFloat for " ++ ty)
            _ -> Right ()
          let key k = dictionaryKey k ty
              names = [n | (n,_,_) <- sigs]
              -- Pass the component dictionaries as ordinary curried method
              -- parameters. The order is type-argument order, then class
              -- declaration order, independent of instance context order.
              given = [("\0ev:" ++ v ++ k, substitute param (HTVar sp v) sig)
                      | v <- vars, (_,k,sig) <- sigs]
              parameters = [PVar sp name | (name,_) <- given]
              implementation (_,k,_) = foldl (HsApp sp) (HsVar sp [key k]) [HsVar sp [name] | (name,_) <- given]
              lower (n,k,sig) =
                let provided = matches methods n
                    chosen = if not (null provided) then provided else case lookup (defaultKey k) defaults of
                      Just f -> [HsMatch sp n [] (HsUnRhs (foldl (HsApp sp) (HsVar sp [f]) (map implementation sigs)) [])]
                      Nothing -> []
                    equations = [HsMatch s (key k) (parameters ++ ps) rhs | HsMatch s _ ps rhs <- chosen]
                    full = foldr (HTFun sp) (substitute param target sig) (map snd given)
                    methCtx = case [c | HsClassDecl _ _ name _ body <- ds, name == cls,
                                    HsTypeSig _ ns c _ <- body,n `elem` ns] of
                      c:_ -> c
                      [] -> Nothing
                    in if null chosen then Left (show sp ++ ": missing method '" ++ n ++ "' for " ++ cls ++ " " ++ ty)
                   else Right [HsTypeSig sp [key k] methCtx full,HsFunBind sp equations]
          case [n | HsMatch _ n _ _ <- concatMap equationsOf methods,not (n `elem` names)] of
            [] -> fmap concat (mapM lower sigs)
            bad:_ -> Left (show sp ++ ": unknown method '" ++ bad ++ "' of " ++ cls)
    expand d@(HsDataDecl sp _ t [] cs deriv) | derivesShow deriv = do
      methods <- instanceMethods m (deriveShow sp t cs)
      pure (d:methods)
    expand d@(HsNewtypeDecl sp _ t [] c deriv) | derivesShow deriv = do
      methods <- instanceMethods m (deriveShow sp t [c])
      pure (d:methods)
    expand d = instanceMethods m d
    monadic v cs =
      let parents = [c | HTApp _ (HTCon _ c) (HTVar _ w) <- cs,w == v]
      in "Monad" `elem` parents && length cs == length parents && all (\p -> p == "Monad" || p == "Functor") parents
    returns v (HTFun _ _ r) = returns v r
    returns v (HTApp _ (HTVar _ w) _) = v == w
    returns _ _ = False
    derivesShow deriv = "Show" `elem` [n | HTCon _ n <- deriv]
    showsType t (HsDataDecl _ _ u [] _ deriv) = t == u && derivesShow deriv
    showsType t (HsNewtypeDecl _ _ u [] _ deriv) = t == u && derivesShow deriv
    showsType t (HsInstDecl _ _ (HTApp _ (HTCon _ "Show") (HTCon _ u)) _) = t == u
    showsType _ _ = False
    validate param (HsTypeSig sp ns (Just (HsContext [HTCon _ "HasCallStack"])) ty) = validate param (HsTypeSig sp ns Nothing ty)
    validate param (HsTypeSig _ _ Nothing (HTFun _ (HTVar _ n) _)) | n == param = Right ()
    validate param (HsTypeSig _ _ Nothing (HTFun _ (HTCon _ _) (HTFun _ (HTVar _ n) _))) | n == param = Right ()
    validate param (HsTypeSig _ _ Nothing (HTFun _ prefix (HTFun _ (HTVar _ n) _))) | n == param && null (typeVars prefix) = Right ()
    validate param (HsTypeSig _ _ Nothing (HTFun _ (HTList _ (HTVar _ n)) _)) | n == param = Right ()
    validate param (HsTypeSig _ _ Nothing (HTFun _ (HTCon _ _) result)) = case result of
      HTApp _ (HTCon _ _) (HTVar _ n) | n == param -> Right ()
      HTList _ (HTTuple _ [HTVar _ n,_]) | n == param -> Right ()
      HTVar _ n | n == param -> Right ()
      _ -> Left "expected class parameter in method result"
    validate _ (HsTypeSig sp _ _ _) = Left (show sp ++ ": unsupported class argument position")
    validate _ _ = Right ()

actionClasses :: [String]
actionClasses = ["Functor","Applicative","Monad","MonadFail","Alternative","MonadPlus"]

-- Generate normal instance declarations for unary newtype wrappers. The
-- representation and each delegation are checked by HM, including the
-- continuation result in bind. No cast or erased type assertion is needed.
derivedActions :: HsDecl -> [HsDecl]
derivedActions (HsNewtypeDecl sp Nothing t [_] constructor classes) =
  let name = case constructor of
        HsConDecl _ c _ -> c
        HsRecConDecl _ c _ -> c
      var n = HsVar sp [n]
      pat n = PVar sp n
      inside n = PCon sp [name] [pat n]
      wrap e = HsApp sp (HsCon sp [name]) e
      call n = foldl (HsApp sp) (var n)
      x = "\0derivedX"
      y = "\0derivedY"
      f = "\0derivedF"
      v = "\0derivedV"
      method n args body = HsFunBind sp [HsMatch sp n args (HsUnRhs (wrap body) [])]
      bindBody = HsLambda sp [pat y] (HsCase sp (call f [var y])
                   [HsAlt sp (inside v) (HsUnRhs (var v) []) []])
      methods "Functor" = [method "fmap" [pat f,inside x] (call "fmap" [var f,var x])]
      methods "Applicative" = [method "pure" [pat x] (call "pure" [var x]),
                               method "<*>" [inside f,inside x] (call "<*>" [var f,var x])]
      methods "Monad" = [method ">>=" [inside x,pat f] (call ">>=" [var x,bindBody])]
      methods "MonadFail" = [method "fail" [pat x] (call "fail" [var x])]
      methods _ = []
  in [HsInstDecl sp Nothing (HTApp sp cls (HTCon sp t)) impl |
       cls@(HTCon _ n) <- classes,impl <- [methods n],not (null impl)]
derivedActions _ = []

-- The wrapper methods have concrete effect parameters. Checking these
-- equations against their signatures also checks the requested functional
-- dependency against the representation (including through type aliases).
derivedEffects :: String -> HsDecl -> [HsDecl]
derivedEffects unit (HsNewtypeDecl sp Nothing t [_] constructor deriv) =
  let name = case constructor of
        HsConDecl _ c _ -> c
        HsRecConDecl _ c _ -> c
      action = HTApp sp (HTCon sp t)
      item = HTVar sp "\0item"
      unitTy = HTTuple sp []
      fn = HTFun sp
      x = "\0effectX"
      f = "\0effectF"
      param = PVar sp
      unwrap = PCon sp [name] [param x]
      method op sig ps args =
        let key = dictionaryKey op ("#" ++ unit ++ "." ++ t)
            body = foldl (HsApp sp) (HsVar sp ["\0io:" ++ op]) [HsVar sp [v] | v <- args]
            rhs = HsUnRhs (HsApp sp (HsCon sp [name]) body) []
        in [HsTypeSig sp [key] Nothing sig,HsFunBind sp [HsMatch sp key ps rhs]]
      constant op a = method op (action a) [] []
      unary op a b = method op (fn a (action b)) [param x] [x]
      scoped op a = method op (fn (fn a a) (fn (action item) (action item))) [param f,unwrap] [f,x]
      derive (HTApp _ (HTCon _ "MonadReader") r) =
        constant "ask" r ++ unary "asks" (fn r item) item ++ unary "reader" (fn r item) item ++ scoped "local" r
      derive (HTApp _ (HTCon _ "MonadState") s) =
        constant "get" s ++ unary "put" s unitTy ++ unary "gets" (fn s item) item ++
        unary "modify" (fn s s) unitTy ++ unary "modify'" (fn s s) unitTy ++
        unary "state" (fn s (HTTuple sp [item,s])) item
      derive (HTApp _ (HTCon _ "MonadWriter") w) =
        unary "tell" w unitTy ++ unary "writer" (HTTuple sp [item,w]) item ++ scoped "censor" w ++
        method "listen" (fn (action item) (action (HTTuple sp [item,w]))) [unwrap] [x]
      derive _ = []
  in concatMap derive deriv
derivedEffects _ _ = []

-- Fully saturate the instance head in each method signature. This checks
-- the remaining kind and keeps the fixed parameters of (M p) identical in
-- all arguments, without conflating p with the fresh element types.
actionHead :: Span -> Maybe HsContext -> HsType -> Either String String
actionHead sp ctx target = case (ctx,typeSpine target []) of
  (Nothing,(HTCon _ t,args)) | length args == length (uniqueNames [v | HTVar _ v <- args]) -> Right t
  (Just (HsContext cs),(HTCon _ t,args)) ->
    let vars = [v | HTVar _ v <- args]
        valid (HTApp _ (HTCon _ c) (HTVar _ v)) = v `elem` vars && (c == "Monoid" || c `elem` actionClasses)
        valid _ = False
    in if length (uniqueNames vars) == length args && all valid cs then Right t
       else Left (show sp ++ ": invalid transformer context")
  _ -> Left (show sp ++ ": unsupported higher-kinded instance head")

actionInstance :: String -> [HsDecl] -> Span -> String -> Maybe HsContext -> HsType -> [HsDecl] -> Either String [HsDecl]
actionInstance unit ds sp cls ctx target methods = do
  checkedHead <- actionHead sp ctx target
  let has parent name = any (\(c,n) -> c == parent && n == name)
        [(c,n) | HsInstDecl _ _ (HTApp _ (HTCon _ c) ty) _ <- ds, (HTCon _ n,_) <- [typeSpine ty []]]
      m = HTApp sp target
      inner = HTVar sp "\0inner"
      context = if cls == "MonadTrans" then Just (HsContext (HTApp sp (HTCon sp "Monad") inner : premises)) else ctx
      premises = case ctx of { Nothing -> []; Just (HsContext cs) -> cs }
      a = HTVar sp "\0a"
      b = HTVar sp "\0b"
      fn = HTFun sp
      bin x y z = fn x (fn y z)
      choice = bin (m a) (m a) (m a)
      (parents,required,optional) = case cls of
        "MonadTrans" -> ([],[("lift",fn (HTApp sp inner a) (HTApp sp (m inner) a))],[])
        "Functor" -> ([],[("fmap",bin (fn a b) (m a) (m b))],[])
        "Applicative" -> (["Functor"],[("pure",fn a (m a)),("<*>",bin (m (fn a b)) (m a) (m b))],[])
        "Monad" -> (["Applicative"],[(">>=",bin (m a) (fn a (m b)) (m b))],[("return",fn a (m a)),(">>",bin (m a) (m b) (m b))])
        "MonadFail" -> (["Monad"],[("fail",fn (HTCon sp "String") (m a))],[])
        "Alternative" -> (["Applicative"],[("empty",m a),("<|>",choice)],[])
        _ -> (["Alternative","Monad"],[("mzero",m a),("mplus",choice)],[])
      equations (HsFunBind _ ms) = ms
      equations (HsPatBind s (PVar _ n) rhs) = [HsMatch s n [] rhs]
      equations _ = []
      eqs = concatMap equations methods
      bad = [n | HsMatch _ n _ _ <- eqs,not (n `elem` map fst (required ++ optional))]
      lower t (n,sig) =
        let k = dictionaryKey n ("#" ++ unit ++ "." ++ t)
            matches = [HsMatch s k ps rhs | HsMatch s name ps rhs <- eqs,n == name]
            fallback = dictionaryKey (if n == "mzero" then "empty" else "<|>") ("#" ++ unit ++ "." ++ t)
            chosen = if null matches && cls == "MonadPlus" then [HsMatch sp k [] (HsUnRhs (HsVar sp [fallback]) [])] else matches
        in if null chosen then Left (show sp ++ ": missing method '" ++ n ++ "' for " ++ cls)
           else Right [HsTypeSig sp [k] context sig,HsFunBind sp chosen]
  case [p | p <- parents,not (has p checkedHead)] of
    p:_ -> Left (show sp ++ ": " ++ cls ++ " requires " ++ p ++ " for " ++ checkedHead)
    [] -> case bad of
      n:_ -> Left (show sp ++ ": unknown method '" ++ n ++ "' of " ++ cls)
      [] -> fmap concat (mapM (lower checkedHead) (required ++ filter (\(n,_) -> any (\(HsMatch _ k _ _) -> n == k) eqs) optional))

-- A constructor can have phantom or otherwise unconstrained parameters.
-- Record the demanded slots on the hidden method name, in head order.
instanceShape :: (String -> String) -> Span -> String -> Maybe HsContext -> HsType -> Either String (String,[String])
instanceShape qualify sp cls ctx target = do
  (name,vars) <- case target of
    HTCon _ t -> Right (qualify t,[])
    HTList _ (HTVar _ v) -> Right ("[]",[v])
    HTTuple _ ts -> do
      vs <- mapM variable ts
      pure ("tuple" ++ show (length ts),vs)
    HTApp _ _ _ -> case typeSpine target [] of
      (HTCon _ t,args) -> do
        vs <- mapM variable args
        pure (qualify t,vs)
      _ -> Left problem
    _ -> Left problem
  let requirements = case ctx of
        Nothing -> []
        Just (HsContext cs) -> cs
      matches v (HTApp _ (HTCon _ c) (HTVar _ w)) = cls == c && v == w
      matches _ _ = False
      needed = [v | v <- vars,any (matches v) requirements]
      mask = [if v `elem` needed then '1' else '0' | v <- vars]
  if length requirements == length needed && length (uniqueNames vars) == length vars
    then Right (if length needed == length vars then name else name ++ "\0slots:" ++ mask,needed)
    else Left problem
  where
    variable (HTVar _ v) = Right v
    variable _ = Left problem
    problem = show sp ++ ": unsupported instance head or mismatched constraints for " ++ cls

substitute :: String -> HsType -> HsType -> HsType
substitute param replacement ty = case ty of
  HTVar _ n | n == param -> replacement
  HTApp sp a b -> HTApp sp (sub a) (sub b)
  HTFun sp a b -> HTFun sp (sub a) (sub b)
  HTList sp a -> HTList sp (sub a)
  HTTuple sp xs -> HTTuple sp (map sub xs)
  _ -> ty
  where sub = substitute param replacement

-- Generate ordinary source equations, so field types and method selection
-- go through the same checker as hand-written Show instances.
deriveShow :: Span -> String -> [HsConDecl] -> HsDecl
deriveShow sp t cs = HsInstDecl sp Nothing (HTApp sp (HTCon sp "Show") (HTCon sp t))
  [HsFunBind sp (map equation cs)]
  where
    equation (HsConDecl s name ts) = render s name (map (\ty -> ("",ty)) ts)
    equation (HsRecConDecl s name fs) = render s name fs
    render s name fs =
      let vars = take (length fs) ["\0field" ++ show i | i <- [1..]]
          lit = HsStrLit s
          var n = HsVar s [n]
          app n = foldl (HsApp s) (var n)
          cat xs = foldr (\x y -> app "++" [x,y]) (lit "") xs
          record = any (\(n,_) -> not (null n)) fs
          field ((label,ty),v) =
            let loc = fieldLocation ty
                value = HsVar loc [v]
            in if record then [lit (if v == head vars then " {" else ", "),lit (label ++ " = "),HsApp loc (HsVar loc ["show"]) value]
               else [lit " ",foldl (HsApp loc) (HsVar loc ["showsPrec"]) [HsIntLit loc 11,value,lit ""]]
          body = cat (lit name : concatMap field (zip fs vars) ++ (if record then [lit "}"] else []))
          text = if null fs then body else HsIf s (app ">" [var "\0p",HsIntLit s 10]) (cat [lit "(",body,lit ")"]) body
      in HsMatch s "showsPrec" [PVar s "\0p",PCon s [name] (map (PVar s) vars),PVar s "\0rest"]
           (HsUnRhs (app "++" [text,var "\0rest"]) [])
    fieldLocation ty = case ty of
      HTStrict s _ -> s
      HTCon s _ -> s
      HTVar s _ -> s
      HTApp s _ _ -> s
      HTList s _ -> s
      HTTuple s _ -> s
      HTFun s _ _ -> s

-- Turn concrete methods into checked, ordinary top-level functions.
instanceMethods :: String -> HsDecl -> Either String [HsDecl]
instanceMethods m (HsInstDecl sp Nothing (HTApp _ (HTCon _ "Exception") target@(HTCon _ t)) methods) = do
  let ty = "#" ++ m ++ "." ++ t
      key = dictionaryKey "displayException" ty
      sig = HsTypeSig sp [key] Nothing (HTFun sp target (HTCon sp "String"))
      lower (HsMatch s "displayException" ps rhs) = Right (HsMatch s key ps rhs)
      lower _ = Left (show sp ++ ": unsupported Exception method")
  eqs <- case methods of
    [] -> Right [HsMatch sp key [] (HsUnRhs (HsVar sp [dictionaryKey "show" ty]) [])]
    [HsPatBind s (PVar _ "displayException") rhs] -> Right [HsMatch s key [] rhs]
    [HsFunBind _ ms] -> mapM lower ms
    _ -> Left (show sp ++ ": expected displayException")
  pure [sig,HsFunBind sp eqs]
instanceMethods m (HsInstDecl sp Nothing (HTApp _ (HTCon _ cls) target@(HTCon _ t)) methods)
  | cls == "Eq" || cls == "Show" || cls == "Ord" = do
    let key method = dictionaryKey method ("#" ++ m ++ "." ++ t)
        fn = HTFun sp
        string = HTCon sp "String"
        bool = HTCon sp "Bool"
        var n = HsVar sp [n]
        app f args = foldl (HsApp sp) (var f) args
        equations (HsFunBind _ ms) = ms
        equations (HsPatBind s (PVar _ n) rhs) = [HsMatch s n [] rhs]
        equations _ = []
        eqs = concatMap equations methods
        provided name = [HsMatch loc (key n) ps rhs | HsMatch loc n ps rhs <- eqs, n == name]
        method name sig args def =
          let user = provided name
              fallback = HsMatch sp (key name) (map (PVar sp) args) (HsUnRhs def [])
          in [HsTypeSig sp [key name] Nothing sig,HsFunBind sp (if null user then [fallback] else user)]
        x = var "\0x"
        y = var "\0y"
        equality name other = method name (fn target (fn target bool)) ["\0x","\0y"]
          (app "not" [app (key other) [x,y]])
        cmp = app (key "compare") [x,y]
        test op con = app op [cmp,HsCon sp ["#Uhs.Base." ++ con]]
        binary n result = method n (fn target (fn target result)) ["\0x","\0y"]
        ordering = binary "compare" (HTCon sp "Ordering")
            (HsIf sp (app "==" [x,y]) (HsCon sp ["#Uhs.Base.EQ"])
              (HsIf sp (app (key "<=") [x,y]) (HsCon sp ["#Uhs.Base.LT"]) (HsCon sp ["#Uhs.Base.GT"]))) ++
          binary "<" bool (test "==" "LT") ++ binary ">" bool (test "==" "GT") ++
          binary "<=" bool (test "/=" "GT") ++ binary ">=" bool (test "/=" "LT") ++
          binary "min" target (HsIf sp (app (key "<=") [x,y]) x y) ++
          binary "max" target (HsIf sp (app (key "<=") [x,y]) y x)
        supported = if cls == "Eq" then ["==","/="] else if cls == "Ord" then ["compare","<",">","<=",">=","min","max"] else ["show","showsPrec"]
    if null eqs || any (\(HsMatch _ name _ _) -> not (name `elem` supported)) eqs
      then Left (show sp ++ ": expected a method of " ++ cls)
      else if cls == "Ord" then if null (provided "compare") && null (provided "<=")
        then Left (show sp ++ ": expected compare or <= for Ord") else Right ordering
      else if cls == "Eq" then Right (equality "==" "/=" ++ equality "/=" "==")
      else Right (method "show" (fn target string) ["\0x"] (app (key "showsPrec") [HsIntLit sp 0,x,HsStrLit sp ""]) ++
                  method "showsPrec" (fn (HTCon sp "Int") (fn target (fn string string))) ["\0prec","\0x","\0y"]
                    (app "++" [app (key "show") [x],y]))
instanceMethods m (HsInstDecl sp Nothing (HTApp _ (HTCon _ "Storable") ty@(HTCon _ t)) methods) =
  fmap concat (mapM method methods)
  where
    int = HTCon sp "Int"
    ptr = HTApp sp (HTCon sp "Ptr") ty
    io = HTApp sp (HTCon sp "IO")
    unit = io (HTTuple sp [])
    fn = HTFun sp
    method (HsFunBind s [HsMatch loc n ps rhs]) = do
      sig <- case n of
        "sizeOf" -> Right (fn ty int)
        "alignment" -> Right (fn ty int)
        "peek" -> Right (fn ptr (io ty))
        "poke" -> Right (fn ptr (fn ty unit))
        "peekElemOff" -> Right (fn ptr (fn int (io ty)))
        "pokeElemOff" -> Right (fn ptr (fn int (fn ty unit)))
        _ -> Left (show sp ++ ": unknown Storable method '" ++ n ++ "'")
      let name = methodName ("#" ++ m ++ "." ++ t) n
      pure [HsTypeSig s [name] Nothing sig,HsFunBind s [HsMatch loc name ps rhs]]
    method _ = Left (show sp ++ ": expected a Storable method definition")
instanceMethods _ (HsInstDecl sp (Just _) _ _) = Left (show sp ++ ": constrained instances require dictionary passing")
instanceMethods _ (HsInstDecl sp _ _ _) = Left (show sp ++ ": unsupported instance head or class not defined in this module")
instanceMethods _ d = Right [d]

-- Avoid rendering a diagnostic for every use. Hash only the start but
-- check the full location and method name for collisions.
type UseKey = (Pos,Pos,String)

useKey :: Span -> String -> UseKey
useKey (Span start end) n = (start,end,n)

useSlot :: UseKey -> Int
useSlot (Pos row col,_,_) = (row * 257 + col) `rem` 65521

-- Keep the module-qualified type for equality. Only the display string
-- drops the qualification. Synonyms have already been expanded by HM.
typeLabel :: Int -> Type -> String
typeLabel p ty = case ty of
  TCon "IOError" -> "IOException"
  TCon name -> reverse (takeWhile (/= '.') (reverse name))
  TList x -> "[" ++ typeLabel 0 x ++ "]"
  TTuple xs -> "(" ++ comma xs ++ ")"
  TApp f x -> parens (p > 1) (typeLabel 1 f ++ " " ++ typeLabel 2 x)
  TFun x y -> parens (p > 0) (typeLabel 1 x ++ " -> " ++ typeLabel 0 y)
  _ -> prettyType ty
  where
    comma [] = ""
    comma [t] = typeLabel 0 t
    comma (t:ts) = typeLabel 0 t ++ "," ++ comma ts
    parens True text = "(" ++ text ++ ")"
    parens False text = text

-- The only code that can construct an exception key or request a projection
-- is emitted here. The runtime keeps the payload opaque until the keys match.
exceptionUse :: [(String,String)] -> Span -> String -> Type -> Either String HsExpr
exceptionUse methods sp name sig = do
  ty <- case (name,sig) of
    ("catch",TFun _ (TFun (TFun e _) _)) -> Right e
    ("Handler",TFun (TFun e _) _) -> Right e
    ("try",TFun _ (TApp _ (TApp (TApp _ e) _))) -> Right e
    ("fromException",TFun _ (TApp _ e)) -> Right e
    (_,TFun e _) -> Right e
    _ -> Left (show sp ++ ": invalid exception operation")
  let anyType = ty == TCon "SomeException"
      native = ty == TCon "IOError"
      key = if native then "" else prettyType ty
      var n = HsVar sp [n]
      con n = HsCon sp ["#Uhs.Base." ++ n]
      app = HsApp sp
      call n = foldl app (var n)
      lam ns = HsLambda sp (map (PVar sp) ns)
      x = var "\0ex"
      act = var "\0action"
      throwAny e = call "\0io:throwAny" [e]
      project yes no = if anyType then app yes x else call "\0io:caseException" [HsStrLit sp key,x,HsTuple sp [yes,no]]
      handle action yes = call "\0io:catchAny" [action,lam ["\0ex"] (project yes (throwAny x))]
  (render,display) <- if native || anyType then Right (var "show",var "\0io:displayException")
    else case (lookup (dictionaryKey "show" key) methods,lookup (dictionaryKey "displayException" key) methods) of
      (Just sh,Just msg) -> Right (var sh,var msg)
      _ -> Left (show sp ++ ": no Exception instance for " ++ key)
  let packed = if native || anyType then x else call "\0io:packException"
                 [HsStrLit sp key,HsTuple sp [app render x,app display x],x]
  pure (case name of
    "displayException" -> display
    "toException" -> lam ["\0ex"] packed
    "fromException" -> lam ["\0ex"] (project (con "Just") (con "Nothing"))
    "throwIO" -> lam ["\0ex"] (throwAny packed)
    "throw" -> lam ["\0ex"] (call "\0io:throwPure" [packed])
    "catch" -> lam ["\0action","\0handler"] (handle act (var "\0handler"))
    "Handler" -> lam ["\0handler"] (app (HsCon sp ["#Control.Exception.HandleSome"])
      (lam ["\0ex"] (project (call "." [con "Just",var "\0handler"]) (con "Nothing"))))
    _ -> lam ["\0action"] (handle (call "fmap" [con "Right",act]) (call "." [var "return",con "Left"])))

actionUse :: (String -> String -> Either String HsExpr) -> Span -> String -> Type -> Either String HsExpr
actionUse methods sp name ty = do
  let var n = HsVar sp [n]
      lam ns = HsLambda sp (map (PVar sp) ns)
      call = foldl (HsApp sp)
      x = var "\0mx"
      y = var "\0my"
      f = var "\0mf"
      v = var "\0mv"
      ctor (TApp t _) = ctor t
      ctor (TCon t) = t
      ctor _ = ""
      target = ctor (actionConstructor ty)
      op = if take 4 name == "\0io:" then drop 4 name else if name == "<$>" then "fmap" else name
      get n = case (target,n) of
        ("IO","pure") -> Right (var "return")
        ("IO","fail") -> Right (call (var ".") [var "ioError",var "userError"])
        ("IO",_) | n `elem` ["fmap",">>=",">>","return"] -> Right (var n)
        ("(,)","fmap") -> Right (HsLambda sp [PVar sp "\0mf",PTuple sp [PVar sp "\0mx",PVar sp "\0my"]]
          (HsTuple sp [x,HsApp sp f y]))
        ("(->)","fmap") -> Right (var ".")
        ("(->)","pure") -> Right (var "const")
        ("(->)","<*>") -> Right (lam ["\0mf","\0mx","\0mv"] (call f [v,call x [v]]))
        ("(->)",">>=") -> Right (lam ["\0mx","\0mf","\0mv"] (call f [call x [v],v]))
        ("[]","fmap") -> Right (var "map")
        ("[]","pure") -> Right (lam ["\0mx"] (HsList sp [x]))
        ("[]",">>=") -> Right (call (var "flip") [var "concatMap"])
        ("[]","fail") -> Right (call (var "const") [HsList sp []])
        ("[]",_) | n == "empty" || n == "mzero" -> Right (HsList sp [])
        ("[]",_) | n == "<|>" || n == "mplus" -> Right (var "++")
        _ -> methods target n
      viaBind = do
        bind <- get ">>="
        inject <- get "pure"
        let result = call inject [call f [v]]
        pure (lam ["\0mx","\0my"] (call bind [x,lam ["\0mf"] (call bind [y,lam ["\0mv"] result])]))
  case op of
    "liftA2" -> do
      mapping <- get "fmap"
      apply <- actionUse methods sp "<*>" ty
      pure (lam ["\0mf","\0mx","\0my"] (call apply [call mapping [f,x],y]))
    "forM" -> do
      traverseList <- actionUse methods sp "mapM" ty
      pure (call (var "flip") [traverseList])
    "mapM" -> do
      bind <- get ">>="
      inject <- get "pure"
      let cons = call (HsCon sp [":"]) [v,var "\0mvs"]
          rest = call bind [y,lam ["\0mvs"] (call inject [cons])]
          step = lam ["\0mx","\0my"] (call bind [call f [x],lam ["\0mv"] rest])
      pure (lam ["\0mf"] (call (var "foldr") [step,call inject [HsList sp []]]))
    "ap" -> viaBind
    "<*>" | target == "IO" || target == "[]" -> viaBind
    "return" -> case get op of
      Right expr -> Right expr
      Left _ -> get ">>=" >> get "pure"
    ">>" -> case get op of
      Right expr -> Right expr
      Left _ -> do
        bind <- get ">>="
        pure (lam ["\0mx","\0my"] (call bind [x,call (var "const") [y]]))
    _ -> get op

specializeUses :: String -> [String] -> [(String,String)] -> S -> [HsDecl] -> Either String [HsDecl]
specializeUses unit keys own (S _ sub _ _ _ ev) ds = do
  pairs <- fmap concat (mapM select uses)
  let insert pair@(key,_) tree = let i = useSlot key in putId i (pair:atId [] i tree) tree
      choices = foldr insert Vacant pairs
      needsStack = any (\(_,n,_) -> isStackPrimitive n || stackFunction n) uses
  if null pairs && null contexts && not needsStack then pure ds else do
    final <- mapM (rewrite choices) ds
    shared <- mapM evidenceBinding (groupNames (Just . evidenceKey) constants)
    pure (shared ++ final)
  where
    uses = methodUses ev
    -- Only canonical, closed dictionaries are constants. Use the inferred
    -- type of this occurrence (including the result) rather than defaulting
    -- an unresolved variable. User instances and forwarded givens stay local.
    canonical sig family = case take 5 family of
      "@ctx:" -> case splitContext family of { (a,b) -> canonical sig a && canonical sig b }
      tag -> tag `elem` ["@num:","@ord:","@equ:"] && argumentAt (drop 5 family) sig == Just tInt
    plainInt = null (numberGiven tInt) && null (orderGiven tInt) && null (eqGiven tInt) &&
      not (any (\k -> dictionaryKey k "Int" `elem` map fst own) ["compare","=="])
    constant n sig = isQualifiedFunction n && intFunctionArity (Scheme [] sig) > 0 &&
      canonical sig (qualifiedFamily n) && plainInt
    constants = [(sp,n,sig) | (sp,n,t) <- uses,isQualifiedFunction n,
                  sig <- [applySubst sub t],constant n sig]
    evidenceKey (_,n,_) = "\0intDict:" ++ unit ++ ":" ++ qualifiedFamily n
    evidenceBinding (use@(sp,n,sig):_) = do
      dict <- contextEvidence sp (qualifiedFamily n) sig
      pure (HsPatBind sp (PVar sp (evidenceKey use)) (HsUnRhs dict []))
    -- Identify the library binding by its globally unique ID, not the
    -- spelling at the call site (which may be qualified or shadowed).
    reductions = [(v,(op,zero)) | (n,op,zero) <- [("sum","+",0),("product","*",1)],
                  Just v <- [lookup ("\0base:" ++ n) own]]
    stackFunction n = isQualifiedFunction n && take 7 (qualifiedFamily n) == "@stack:"
    rewrite choices (HsFunBind s ms) = fmap (HsFunBind s) (mapM (rewriteMatch choices) ms)
    rewrite choices d = fixDecl (table choices Nothing) d
    rewriteMatch choices match@(HsMatch sp n _ _) =
      let parent = if stackFunction n then Just (HsVar sp [dictArg n]) else case [d | ("@stk:",d,_) <- unpackContext sp n tUnit] of
            d:_ -> Just d
            [] -> Nothing
      in fixMatch (table choices parent) match
    table choices parent = FixTable [] [] [] (resolve choices parent) False
    resolve choices parent sp n =
      let stack = maybe (HsStrLit sp "") id parent
          append a b = HsApp sp (HsApp sp (HsVar sp ["++"]) a) b
          frame = HsStrLit sp ("  " ++ drop 7 (qualifiedFamily n) ++ ", called at " ++ unit ++ ":" ++ show sp ++ "\n")
          msg = "\0message"
      in if stackFunction n then HsApp sp (HsVar sp [n]) (append frame stack)
         else if n == "\0io:callStack" then stack
         else if n == "\0io:prettyCallStack" then HsVar sp ["id"]
         else if n == "\0io:traceStack" then HsLambda sp [PVar sp msg]
           (HsApp sp (HsVar sp ["trace"]) (append (HsVar sp [msg]) (append (HsStrLit sp "\n") stack)))
         else if needsEvidence n || n `elem` ["magnitude","literal","fraction","fromIntegral","+","-","*","/","^","div","mod","quot","rem","peek","poke","peekElemOff","pokeElemOff","sizeOf","alignment"]
           then let k = useKey sp n in maybe (HsVar sp [n]) id (lookup k (atId [] (useSlot k) choices))
           else HsVar sp [n]
    givens = [(dropWhile (/= '\0') (drop 1 n),n,applySubst sub t) | (_,n,t) <- uses, isGiven n]
    contexts = concat [unpackContext sp key (applySubst sub t) | (sp,n,t) <- uses, isGiven n,
                key <- [dropWhile (/= '\0') (drop 1 n)], isQualifiedFunction key,
                not (stackFunction key)]
    unpackContext sp key ty = unpack sp (HsVar sp [dictArg key]) (qualifiedFamily key) ty
    splitContext family = (takeWhile (/= '|') (drop 5 family),drop 1 (dropWhile (/= '|') family))
    -- Reassembling two halves of a given context introduces a chain of
    -- projections on recursive calls. Only cancel compiler-built products
    -- from the same dictionary path, never a possibly bottom source pair.
    pairContext sp (HsApp _ (HsVar _ ["fst"]) a) (HsApp _ (HsVar _ ["snd"]) b)
      | samePath a b = a
    pairContext sp a b = HsTuple sp [a,b]
    samePath (HsVar _ [x]) (HsVar _ [y]) = x == y && take 12 x == "\0dictionary:"
    samePath (HsApp _ (HsVar _ [f]) x) (HsApp _ (HsVar _ [g]) y) =
      f == g && (f == "fst" || f == "snd") && samePath x y
    samePath _ _ = False
    unpack sp arg family ty =
      let proj k = HsApp sp (HsVar sp [k]) arg
      in case ty of
        _ | take 5 family == "@ctx:" -> case splitContext family of
          (a,b) -> unpack sp (proj "fst") a ty ++ unpack sp (proj "snd") b ty
        _ | family == "@stk:" -> [(family,arg,tUnit)]
        _ | take 5 family == "@cls:" -> case argumentAt (actionPath family) ty of
          Just a -> [(actionClass family,arg,a)]
          Nothing -> []
        _ | take 5 family == "@act:" -> case argumentAt (actionPath family) ty of
          Just m -> [("@act:" ++ actionClass family,arg,m)]
          Nothing -> []
        _ | take 5 family `elem` ("@num:":map snd valueConstraints) -> case argumentAt (drop 5 family) ty of
          Just a -> [(take 5 family,arg,a)]
          Nothing -> []
        _ -> []
    members cls = [k | k <- keys,classFamily k == cls]
    pack _ [x] = x
    pack sp (x:xs) = HsTuple sp [x,pack sp xs]
    pack sp [] = HsTuple sp []
    project sp key dict [k] | k == key = Right dict
    project sp key dict (k:ks) = if k == key then Right (HsApp sp (HsVar sp ["fst"]) dict)
      else project sp key (HsApp sp (HsVar sp ["snd"]) dict) ks
    project sp _ _ [] = Left (show sp ++ ": method missing from dictionary")
    actionPath family = takeWhile (/= ':') (drop 5 family)
    actionClass family = drop 1 (dropWhile (/= ':') (drop 5 family))
    actionMembers family = case family of
      "Functor" -> ["fmap"]
      "Applicative" -> ["fmap","pure","<*>"]
      "Monad" -> ["fmap","pure","<*>",">>=",">>","return"]
      "MonadFail" -> actionMembers "Monad" ++ ["fail"]
      "Alternative" -> actionMembers "Applicative" ++ ["empty","<|>"]
      "MonadPlus" -> actionMembers "Monad" ++ ["empty","<|>","mzero","mplus"]
      _ -> actionMembers "Monad" ++ members family
    actionDictionary sp family m = case [d | (c,d,t) <- contexts,c == "@act:" ++ family,t == m] of
      d:_ -> Right d
      [] -> fmap (pack sp) (mapM (actionMethod sp m) (actionMembers family))
    actionMethod sp m name = actionUse (resolveMethod sp m) sp name (TApp m tUnit)
    resolveMethod sp m target name =
      let available = [(d,fields) | (c,d,t) <- contexts,t == m,take 5 c == "@act:",
                       fields <- [actionMembers (drop 5 c)],name `elem` fields]
          missing = Left (show sp ++ ": no instance for '" ++ name ++ "' at " ++ prettyType m)
      in case available of
        (d,fields):_ -> project sp name d fields
        [] -> case lookup (dictionaryKey name target) own of
          Just impl | isClassMethod name && take 8 impl == "\0q:@act:" -> case m of
            -- User-defined monadic methods can have any arity (including
            -- zero). Their premise describes the transformer parameter,
            -- not a fixed position in a built-in bind or fmap signature.
            TApp _ inner -> do
              dict <- actionDictionary sp (actionClass (qualifiedFamily impl)) inner
              pure (HsApp sp (HsVar sp [impl]) dict)
            _ -> missing
          Just impl | isQualifiedFunction impl -> do
            -- Use the method's actual argument positions: WriterT needs
            -- both the log's Monoid and the underlying Monad dictionary.
            let ma = TApp m tUnit
                sig = case name of
                  "empty" -> ma
                  "mzero" -> ma
                  "fmap" -> fun2 (TFun tUnit tUnit) ma ma
                  "pure" -> TFun tUnit ma
                  "return" -> TFun tUnit ma
                  "fail" -> TFun tString ma
                  "<*>" -> fun2 (TApp m (TFun tUnit tUnit)) ma ma
                  ">>=" -> fun2 ma (TFun tUnit ma) ma
                  "lift" -> case m of { TApp _ inner -> TFun (TApp inner tUnit) ma; _ -> ma }
                  _ -> fun2 ma ma ma
            dict <- contextEvidence sp (qualifiedFamily impl) sig
            pure (HsApp sp (HsVar sp [impl]) dict)
          Just impl -> Right (HsVar sp [impl])
          Nothing -> missing
    -- The signature has already been checked against the selected effect
    -- by checkEffects. Use the typed library helper, lifting through ReaderT
    -- without discarding its environment or changing the scope of listen.
    effectUse sp op ty =
      let m = actionConstructor ty
          target = showHead m
          var n = HsVar sp [n]
          app = HsApp sp
          arg = "\0effectArg"
          lambda = HsLambda sp [PVar sp arg]
          lower inner (TApp outer a) | outer == m = TApp inner a
          lower inner (TFun a b) = TFun (lower inner a) (lower inner b)
          lower _ other = other
          missing = Left (show sp ++ ": no " ++ op ++ " for " ++ prettyType m)
      in case lookup (dictionaryKey op target) own of
        Just impl -> specializeMethod sp impl ty
        Nothing -> case m of
          TApp (TApp (TCon "#Control.Monad.Reader.ReaderT") _) inner -> do
            nested <- effectUse sp op (lower inner ty)
            if op == "listen" || op == "censor" then case lookup (dictionaryKey "mapReaderT" target) own of
              Nothing -> missing
              Just mapping -> pure (if op == "listen" then app (var mapping) nested
                else lambda (app (var mapping) (app nested (var arg))))
            else do
              inject <- actionMethod sp m "lift"
              pure (if op == "get" then app inject nested else lambda (app inject (app nested (var arg))))
          _ -> missing
    receiver = methodReceiver
    evidence sp key t = case [n | (k,n,ty) <- givens, k == key,receiver k ty == t] of
      n:_ -> Right (HsVar sp [n])
      [] -> case [v | (cls,v,ty) <- contexts, cls == classFamily key,ty == t] of
        v:_ -> project sp key v (members (classFamily key))
        [] -> concrete sp key t
    concrete sp key t = case t of
        TCon name -> applyInstance sp key name []
        TList (TCon "Char") | dictionaryKey key "String" `elem` map fst own -> applyInstance sp key "String" []
        TList x -> applyInstance sp key "[]" [x]
        TTuple xs -> applyInstance sp key ("tuple" ++ show (length xs)) xs
        TApp _ _ -> applicationEvidence sp key t []
        _ -> Left (show sp ++ ": cannot determine the instance for " ++ drop 7 key)
    applicationEvidence sp key (TApp f x) args = applicationEvidence sp key f (x:args)
    applicationEvidence sp key (TCon name) args = applyInstance sp key name args
    applicationEvidence sp key _ _ = Left (show sp ++ ": cannot determine instance head for " ++ drop 7 key)
    applied key ty args =
      let name = dictionaryKey key ty
          marker = name ++ "\0slots:"
          width = length marker
      in case lookup name own of
        Just fn -> Just (fn,args)
        Nothing -> case [(fn,[arg | (arg,'1') <- zip args mask]) | (k,fn) <- own,
                         take width k == marker,mask <- [drop width k],length mask == length args] of
          x:_ -> Just x
          [] -> Nothing
    applyInstance sp key ty args = case applied key ty args of
      Just (impl,components) -> do
        let needed = [(method,t) | t <- components,method <- members (classFamily key)]
        supplied <- mapM (\(method,t) -> evidence sp method t) needed
        let fn = if stackFunction impl then HsApp sp (HsVar sp [impl]) (HsStrLit sp ("  " ++ reverse (takeWhile (/= ':') (reverse key)) ++ ", called at " ++ unit ++ ":" ++ show sp ++ "\n")) else HsVar sp [impl]
        pure (foldl (HsApp sp) fn supplied)
      Nothing -> Left (show sp ++ ": missing instance for " ++ drop 7 key ++ " at " ++ ty)
    typeRep sp t = case [v | ("@type:",v,arg) <- contexts,t == arg] of
      v:_ -> Right v
      [] -> if null (freeVarsType t) then Right (foldl (HsApp sp) (HsCon sp ["#Data.Typeable.TypeRep"])
              [HsStrLit sp (prettyType t),HsStrLit sp (typeLabel 0 t)])
            else Left (show sp ++ ": cannot determine Typeable evidence for " ++ prettyType t)
    supply sp family arg = case [v | (cls,v,t) <- contexts, cls == family,t == arg] of
      v:_ -> Right v
      [] -> if family == "@type:" then typeRep sp arg
            else fmap (pack sp) (mapM (\method -> evidence sp method arg) (members family))
    orderGiven t = [v | ("@ord:",v,a) <- contexts,a == t]
    eqGiven t = [v | ("@equ:",v,a) <- contexts,a == t]
    equality sp t = case eqGiven t of
      v:_ -> Right v
      [] -> case orderGiven t of
        v:_ -> Right (orderOp sp "==" v)
        [] | functional t -> Left (show sp ++ ": no equality on functions")
           | otherwise -> Right (HsVar sp [maybe "==" id (lookup (dictionaryKey "==" (prettyType t)) own)])
    monoMembers "@sem:" = ["<>"]
    monoMembers _ = ["<>","mempty","mappend","mconcat"]
    monoEvidence sp n t =
      let given = [(v,monoMembers cls) | (cls,v,a) <- contexts,a == t,cls `elem` ["@mon:","@sem:"],n `elem` monoMembers cls]
          outer (TApp f _) = outer f
          outer (TCon ty) = ty
          outer _ = ""
          var v = HsVar sp [v]
      in case given of
        (v,fields):_ -> project sp n v fields
        [] -> case t of
          TTuple [x,y] | n == "mempty" || n == "<>" || n == "mappend" -> do
            a <- monoEvidence sp n x
            b <- monoEvidence sp n y
            let pair u v = HsTuple sp [u,v]
                names = ["\0logLeft","\0logRight"]
                component combine field = foldl (HsApp sp) combine [HsApp sp (var field) (var k) | k <- names]
            pure (if n == "mempty" then pair a b else HsLambda sp (map (PVar sp) names)
                    (pair (component a "fst") (component b "snd")))
          _ -> concreteMonoid sp n t (outer t)
    concreteMonoid sp n t key =
      let var v = HsVar sp [v]
          sig = if n == "mempty" then t else if n == "mconcat" then TFun (TList t) t else fun2 t t t
      in case lookup (dictionaryKey n key) own of
          Just impl -> specializeMethod sp impl sig
          Nothing | key `elem` ["#Data.Map.Internal.Map","#Data.Set.Set"] && n == "mempty" ->
            case lookup (dictionaryKey "empty" key) own of
              Just impl -> Right (var impl)
              Nothing -> Left (show sp ++ ": missing empty collection for " ++ key)
          Nothing | key `elem` ["#Data.Map.Internal.Map","#Data.Set.Set"] && n == "<>" ->
            case lookup (dictionaryKey "union" key) own of
              Just impl -> specializeMethod sp impl (fun2 t t t)
              Nothing -> Left (show sp ++ ": missing union for " ++ key)
          Nothing | n == "mappend" -> monoEvidence sp "<>" t
          -- Packed types concatenate in one pass. Repeated strict append
          -- would copy every prefix and exhaust the C stack on long lists.
          Nothing | n == "mconcat" && key `elem` ["Text","ByteString"] ->
            fmap var (choose sp n (TFun (TList t) t))
          Nothing | n == "mconcat" && isList t -> Right (var "concat")
          Nothing | n == "mconcat" -> do
            append <- monoEvidence sp "mappend" t
            zero <- monoEvidence sp "mempty" t
            pure (foldl (HsApp sp) (var "foldr") [append,zero])
          Nothing -> fmap var (choose sp n (if n == "mempty" then t else TFun t t))
    isList (TList _) = True
    isList _ = False
    -- Structural descriptors suffice for built-in fields. Compose user
    -- renderers when a field has its own Show implementation or evidence.
    showHead (TApp f _) = showHead f
    showHead (TCon k) = k
    showHead _ = ""
    specialShow t = case t of
      TTuple fields -> any specialShow fields
      TList a -> specialShow a
      _ | isRatio t -> True
      TApp _ _ -> dictionaryKey "show" (showHead t) `elem` map fst own
      TCon k -> dictionaryKey "show" k `elem` map fst own
      _ -> any (\(c,_,u) -> c == "@sho:" && u == t) contexts
    specializeMethod sp impl sig = if not (isQualifiedFunction impl) then Right (HsVar sp [impl]) else do
      d <- contextEvidence sp (qualifiedFamily impl) sig
      pure (HsApp sp (HsVar sp [impl]) d)
    showEvidence sp t = case [v | ("@sho:",v,a) <- contexts,a == t] of
      v:_ -> Right v
      [] -> case t of
        _ | isRatio t -> ratioExpr sp t "ratioShow"
        TApp _ _ | specialShow t -> case lookup (dictionaryKey "show" (showHead t)) own of
          Just impl -> specializeMethod sp impl (TFun t tString)
          Nothing -> Left (show sp ++ ": missing Show instance for " ++ prettyType t)
        TList a | specialShow a -> case lookup "\0showList" own of
          Just helper -> fmap (HsApp sp (HsVar sp [helper])) (showEvidence sp a)
          Nothing -> Left (show sp ++ ": missing list renderer")
        TTuple fields | specialShow t -> do
          renderers <- mapM (showEvidence sp) fields
          let names = ["\0component" ++ show i | i <- [1..length fields]]
              tag = HsStrLit sp
              cat x y = HsApp sp (HsApp sp (HsVar sp ["++"]) x) y
              field (render,n) = cat (tag (if n == head names then "(" else ",")) (HsApp sp render (HsVar sp [n]))
          pure (HsLambda sp [PTuple sp (map (PVar sp) names)] (foldr cat (tag ")") (map field (zip renderers names))))
        _ -> case lookup (dictionaryKey "show" (prettyType t)) own of
          Just impl -> Right (HsVar sp [impl])
          Nothing -> fmap (\n -> HsVar sp [n]) (choose sp "show" (TFun t tString))
    comparison sp arg | isRatio arg = ratioExpr sp arg "ratioCompare"
    comparison sp (TApp (TCon "#Data.Ord.Down") a) = do
      cmp <- comparison sp a
      let field x = PCon sp ["#Data.Ord.Down"] [PVar sp x]
      pure (HsLambda sp [field "\0downA",field "\0downB"]
        (foldl (HsApp sp) cmp [HsVar sp ["\0downB"],HsVar sp ["\0downA"]]))
    comparison sp arg =
      let var v = HsVar sp [v]
          order k = HsCon sp ["#Uhs.Base." ++ k]
          op k = HsApp sp (HsApp sp (var k) (var "\0left")) (var "\0right")
          cmp = HsLambda sp [PVar sp "\0left",PVar sp "\0right"]
            (HsIf sp (op "<") (order "LT") (HsIf sp (op "==") (order "EQ") (order "GT")))
      in if functional arg then Left (show sp ++ ": no ordering on functions") else case orderGiven arg of
        v:_ -> Right v
        [] -> case lookup (dictionaryKey "compare" (prettyType arg)) own of
          Just impl -> Right (var impl)
          Nothing -> Right cmp
    orderOp sp n cmp =
      let x = HsVar sp ["\0left"]
          y = HsVar sp ["\0right"]
          result = HsApp sp (HsApp sp cmp x) y
          test k op = HsApp sp (HsApp sp (HsVar sp [op]) result) (HsCon sp ["#Uhs.Base." ++ k])
          body = case n of
            "<" -> test "LT" "=="
            ">" -> test "GT" "=="
            "<=" -> test "GT" "/="
            ">=" -> test "LT" "/="
            "min" -> HsIf sp (test "GT" "==") y x
            "max" -> HsIf sp (test "GT" "==") x y
            _ -> test "EQ" n
      in if n == "compare" then cmp else HsLambda sp [PVar sp "\0left",PVar sp "\0right"] body
    numericMembers = ["+","-","*","negate","abs","fromIntegral"]
    numberGiven t = [v | ("@num:",v,arg) <- contexts,arg == t]
    numericEvidence sp t = case numberGiven t of
      d:_ -> Right d
      [] -> do
        let arg = case t of
              TVar _ -> tInt
              _ -> t
            entry n = fmap (\v -> HsVar sp [v]) (choose sp n (if n == "abs" || n == "negate" then TFun arg arg else arg))
        fmap (pack sp) (mapM entry numericMembers)
    numberType n t = if n == "abs" || n == "negate" then receiver n t else t
    foldEvidence sp t = case [d | ("@fld:",d,arg) <- contexts,arg == t] of
      d:_ -> Right d
      [] -> case t of
        TCon "[]" -> Right (HsVar sp ["id"])
        TCon "#Uhs.Base.Maybe" ->
          let alt name ps body = HsAlt sp (PCon sp ["#Uhs.Base." ++ name] ps) (HsUnRhs body []) []
          in Right (HsLambda sp [PVar sp "\0fold"] (HsCase sp (HsVar sp ["\0fold"])
             [alt "Nothing" [] (HsList sp []),alt "Just" [PVar sp "\0item"] (HsList sp [HsVar sp ["\0item"]])]))
        _ -> let outer (TApp f _) = outer f
                 outer (TCon k) = k
                 outer _ = ""
             in case lookup (dictionaryKey "elems" (outer t)) own of
               Just impl -> Right (HsVar sp [impl])
               Nothing -> Left (show sp ++ ": no Foldable instance for " ++ prettyType t)
    select :: (Span,String,Type) -> Either String [(UseKey,HsExpr)]
    select (_,n,_) | isGiven n || stackFunction n || isStackPrimitive n = Right []
    select (sp,n,ty) | n == "minBound" || n == "maxBound" = do
      let lower = n == "minBound"
          limit a b = if lower then a else b
      bound <- case applySubst sub ty of
        TCon "Int" -> Right (limit (HsNegApp sp (HsIntLit sp minBound)) (HsIntLit sp maxBound))
        TCon "Bool" -> Right (HsCon sp [limit "False" "True"])
        TCon "Char" -> Right (HsCharLit sp (toEnum (limit 0 1114111)))
        TCon "#Uhs.Base.Ordering" -> Right (HsCon sp [limit "#Uhs.Base.LT" "#Uhs.Base.GT"])
        t -> Left (show sp ++ ": cannot select Bounded instance for " ++ prettyType t)
      pure [(useKey sp n,bound)]
    select (sp,"foldr",ty) = case applySubst sub ty of
      TFun _ (TFun _ (TFun (TApp m _) _)) -> do
        convert <- foldEvidence sp m
        let ns = ["\0foldF","\0foldZ","\0foldXs"]
            var v = HsVar sp [v]
            args = [var "\0foldF",var "\0foldZ",HsApp sp convert (var "\0foldXs")]
        pure [(useKey sp "foldr",HsLambda sp (map (PVar sp) ns) (foldl (HsApp sp) (var "foldr") args))]
      _ -> Right []
    select (sp,n,ty) | isEffect n = do
      fn <- effectUse sp (drop 4 n) (applySubst sub ty)
      pure [(useKey sp n,fn)]
    select (sp,"\0io:toList",ty) = case applySubst sub ty of
      TFun arg _ -> do
        fn <- foldEvidence sp (actionConstructor arg)
        pure [(useKey sp "\0io:toList",fn)]
      _ -> Left (show sp ++ ": invalid toList use")
    select (sp,"magnitude",ty) | applySubst sub ty /= TCon "Integer" = Right []
    select (sp,"\0integerRange",ty) | applySubst sub ty == TCon "Integer" =
      case lookup "\0integerRange" own of
        Just fn -> Right [(useKey sp "\0integerRange",HsVar sp [fn])]
        Nothing -> Left (show sp ++ ": missing Integer enumeration helper")
    select (_,"\0integerRange",_) = Right []
    select (sp,n,_) | n == "\0io:bigLiteral" || n == "magnitude" = case lookup "\0bigLiteral" own of
      Just fn -> Right [(useKey sp n,HsVar sp [fn])]
      Nothing -> Left (show sp ++ ": missing Integer literal reader")
    select (sp,n,ty) | n == "literal" || n `elem` numericMembers = do
      let t = applySubst sub ty
      case numberGiven (numberType n t) of
        [] -> ordinary sp n t
        d:_ -> do
          v <- project sp (if n == "literal" then "fromIntegral" else n) d numericMembers
          pure [(useKey sp n,v)]
    select (sp,"encodeFloat",ty) = case applySubst sub ty of
      TFun _ (TFun _ r) -> Right [(useKey sp "encodeFloat",HsVar sp [if r == TCon "Float" then "\0io:encodeSingle" else "\0io:encodeDouble"])]
      _ -> Left (show sp ++ ": invalid encodeFloat type")
    select (sp,"fromInteger",ty) = case applySubst sub ty of
      TFun _ r | isRatio r -> do
        expr <- ratioExpr sp r "ratioInteger"
        pure [(useKey sp "fromInteger",expr)]
      TFun _ r -> do
        let via op = HsLambda sp [PVar sp "\0integer"] (foldl (HsApp sp) (HsVar sp [op]) [HsVar sp ["\0integer"],HsIntLit sp 1])
            result = case r of
              TCon "Integer" -> HsVar sp ["id"]
              TCon "Float" -> via "\0io:ratioToFloat"
              TCon "Double" -> via "\0io:ratioToDouble"
              TVar v | fractionalId v -> via "\0io:ratioToDouble"
              _ -> HsVar sp ["\0io:integerToInt"]
        pure [(useKey sp "fromInteger",result)]
      _ -> Left (show sp ++ ": invalid fromInteger type")
    select (sp,n,ty) | n == "fromEnum" || n == "toEnum" = case applySubst sub ty of
      TFun a b -> case lookup (dictionaryKey n (prettyType (if n == "fromEnum" then a else b))) own of
        Just f -> Right [(useKey sp n,HsVar sp [f])]
        Nothing | n == "toEnum" && b == tInt -> Right [(useKey sp n,HsVar sp ["id"])]
        Nothing | n == "toEnum" && b /= tChar -> Left (show sp ++ ": cannot resolve toEnum result " ++ prettyType b)
        Nothing -> Right []
      _ -> Left (show sp ++ ": invalid Enum method")
    select (sp,n,ty) | n == "null" || n == "length" = case applySubst sub ty of
      TFun (TList _) _ -> Right []
      TFun arg _ ->
        let outer (TApp f _) = outer f
            outer (TCon k) = k
            outer _ = ""
            method = if n == "null" then n else "size"
        in case lookup (dictionaryKey method (outer arg)) own of
          Just impl -> Right [(useKey sp n,HsVar sp [impl])]
          Nothing -> do
            convert <- foldEvidence sp (actionConstructor arg)
            pure [(useKey sp n,HsApp sp (HsApp sp (HsVar sp ["."]) (HsVar sp [n])) convert)]
      _ -> Left (show sp ++ ": invalid Foldable method")
    select (sp,n,ty) | isActionMethod n = do
      -- Locate m in the uninstantiated result m a. Substitution can turn
      -- it into r -> a, indistinguishable from another method argument.
      expr <- actionMethod sp (applySubst sub (actionConstructor ty)) n
      case expr of
        HsVar _ [same] | n == same -> pure []
        _ -> pure [(useKey sp n,expr)]
    select (sp,n,ty) | isReflection n = do
      expr <- case (drop 4 n,applySubst sub ty) of
        ("typeOf",TFun arg _) -> do
          rep <- typeRep sp arg
          pure (HsApp sp (HsVar sp ["const"]) rep)
        ("cast",TFun arg (TApp _ result)) -> do
          a <- typeRep sp arg
          b <- typeRep sp result
          pure (HsIf sp (HsApp sp (HsApp sp (HsVar sp ["=="]) a) b)
            (HsCon sp ["#Uhs.Base.Just"]) (HsApp sp (HsVar sp ["const"]) (HsCon sp ["#Uhs.Base.Nothing"])))
        (op,t) -> exceptionUse own sp op t
      pure [(useKey sp n,expr)]
    select (sp,n,ty) | isQualifiedFunction n =
      let sig = applySubst sub ty
      in case (lookup n reductions,sig) of
        (Just (op,z),TFun (TList t) r) | t == tInt && r == tInt ->
          Right [(useKey sp n,foldl (HsApp sp) (HsVar sp ["foldr"]) [HsVar sp [op],HsIntLit sp z])]
        _ | constant n sig -> Right [(useKey sp n,HsApp sp (HsVar sp [n]) (HsVar sp [evidenceKey (sp,n,sig)]))]
        _ -> do
          dict <- contextEvidence sp (qualifiedFamily n) sig
          pure [(useKey sp n,HsApp sp (HsVar sp [n]) dict)]
    select (sp,n,ty) | n `elem` monoidMethods = do
      let arg = case (n,applySubst sub ty) of
            ("mconcat",TFun _ r) -> r
            ("mempty",t) -> t
            (_,TFun t _) -> t
            (_,t) -> t
      impl <- monoEvidence sp n arg
      pure [(useKey sp n,impl)]
    select (sp,n,ty) | n == "showList" || (n `elem` ["show","print","shows"] && specialShow (receiver n (applySubst sub ty))) = do
      render <- showEvidence sp (receiver n (applySubst sub ty))
      let post = if n == "print" then "putStrLn" else "++"
          fn = if n == "show" then render else HsApp sp (HsApp sp (HsVar sp ["."]) (HsVar sp [post])) render
      pure [(useKey sp n,fn)]
    select (sp,n,ty) | isClassMethod n = do
      value <- evidence sp n (receiver n (applySubst sub ty))
      pure [(useKey sp n,value)]
    select (sp,"\0io:%",ty) = case applySubst sub ty of
      TFun _ (TFun _ r) -> do
        expr <- ratioExpr sp r "ratioMake"
        pure [(useKey sp "\0io:%",expr)]
      _ -> Left (show sp ++ ": invalid ratio constructor type")
    select (sp,"fromRational",ty) = do
      let name = case applySubst sub ty of
            TFun _ (TCon "Float") -> "ratioToFloat"
            _ -> "ratioToDouble"
          x = "\0numerator"
          y = "\0denominator"
          pat = PCon sp ["#Uhs.Ratio.Ratio"] [PVar sp x,PVar sp y]
          expr = HsLambda sp [pat] (foldl (HsApp sp) (HsVar sp ["\0io:" ++ name]) [HsVar sp [x],HsVar sp [y]])
      result <- case applySubst sub ty of
        TFun _ r | r == tRatio -> Right (HsVar sp ["id"])
        TFun _ r | isRatio r -> ratioExpr sp r "ratioFrom"
        _ -> Right expr
      pure [(useKey sp "fromRational",result)]
    select (sp,n,ty) | n `elem` ["compare","<",">","<=",">=","min","max","==","/="] = do
      let arg = receiver n (applySubst sub ty)
      if functional arg then Left (show sp ++ ": no instance for '" ++ n ++ "' on a function type")
      else if n `elem` ["==","/="] && not (null (eqGiven arg)) then do
        eq <- equality sp arg
        let names = ["\0left","\0right"]
            neq = HsLambda sp (map (PVar sp) names) (HsApp sp (HsVar sp ["not"])
                    (foldl (HsApp sp) eq [HsVar sp [k] | k <- names]))
        pure [(useKey sp n,if n == "==" then eq else neq)]
      else if showHead arg == "#Data.Ord.Down" || (isRatio arg && n /= "==" && n /= "/=") then do
        cmp <- comparison sp arg
        pure [(useKey sp n,orderOp sp n cmp)]
      else case orderGiven arg of
        v:_ -> pure [(useKey sp n,orderOp sp n v)]
        [] -> case lookup (dictionaryKey n (prettyType arg)) own of
          Just impl -> pure [(useKey sp n,HsVar sp [impl])]
          Nothing -> if n /= "compare" then pure [] else do
            cmp <- comparison sp arg
            pure [(useKey sp n,cmp)]
    select (sp,"showsPrec",ty) = case applySubst sub ty of
      TFun _ (TFun arg _) -> do
        let var v = HsVar sp [v]
            call f = foldl (HsApp sp) (var f)
            p = var "\0prec"
            x = var "\0value"
            txt = var "\0text"
            negative = call "==" [call "head" [txt],HsCharLit sp '-']
            wrap = call "&&" [call ">" [p,HsIntLit sp 6],negative]
            wrapped = call "++" [HsStrLit sp "(",call "++" [txt,HsStrLit sp ")"]]
            body = if isRatio arg then HsIf sp (call ">" [p,HsIntLit sp 7]) wrapped txt
                   else if arg `elem` [tInt,tDouble,TCon "Float",TCon "Integer"] then HsIf sp wrap wrapped txt else txt
        method <- case lookup (dictionaryKey "showsPrec" (showHead arg)) own of
          Just impl -> specializeMethod sp impl (applySubst sub ty)
          Nothing -> do
            render <- showEvidence sp arg
            pure (HsLambda sp [PVar sp "\0prec",PVar sp "\0value",PVar sp "\0tail"]
              (HsApp sp (HsLambda sp [PVar sp "\0text"] (call "++" [body,var "\0tail"])) (HsApp sp render x)))
        pure [(useKey sp "showsPrec",method)]
      _ -> Left (show sp ++ ": invalid showsPrec type")
    select (sp,n,ty) | n `elem` ["show","shows","print"] = case applySubst sub ty of
      TFun (TCon t) _ ->
        let method = if n == "print" then "show" else if n == "shows" then "showsPrec" else n
        in case lookup (dictionaryKey method t) own of
          Nothing -> Right []
          Just impl ->
            let fn = HsVar sp [impl]
                call = case n of
                  "print" -> HsApp sp (HsApp sp (HsVar sp ["."]) (HsVar sp ["putStrLn"])) fn
                  "shows" -> HsApp sp fn (HsIntLit sp 0)
                  _ -> fn
            in Right [(useKey sp n,call)]
      concreteType -> ordinary sp n concreteType
    select (sp,n,ty) = do
      ordinary sp n (applySubst sub ty)
    contextEvidence sp family ty = case take 5 family of
      "@stk:" -> Right (HsStrLit sp ("  called at " ++ unit ++ ":" ++ show sp ++ "\n"))
      "@cls:" -> case argumentAt (actionPath family) ty of
        Just a -> supply sp (actionClass family) a
        Nothing -> Left (show sp ++ ": cannot locate class argument")
      "@ctx:" -> case splitContext family of
        (a,b) -> do
          x <- contextEvidence sp a ty
          y <- contextEvidence sp b ty
          pure (pairContext sp x y)
      "@act:" -> case argumentAt (actionPath family) ty of
        Nothing -> Left (show sp ++ ": cannot locate monad argument")
        Just m -> actionDictionary sp (actionClass family) m
      tag -> case argumentAt (drop 5 family) ty of
        Nothing -> Left (show sp ++ ": cannot locate constrained argument")
        Just arg -> case tag of
          "@equ:" -> equality sp arg
          "@ord:" -> comparison sp arg
          "@num:" -> numericEvidence sp arg
          "@fld:" -> foldEvidence sp arg
          "@sho:" -> showEvidence sp arg
          _ -> fmap (pack sp) (mapM (\method -> monoEvidence sp method arg) (monoMembers tag))
    ordinary sp n ty = do
      name <- choose sp n ty
      pure (if n == name then [] else [(useKey sp n,HsVar sp [name])])
    ratioExpr sp t name = fmap (\fn -> HsVar sp [fn]) (ratioMethod sp t name)
    ratioMethod :: Span -> Type -> String -> Either String String
    ratioMethod sp t name =
      let suffix = case t of
            TApp _ (TCon "Int") -> "I"
            _ -> ""
      in case lookup (dictionaryKey (name ++ suffix) "Rational") own of
        Just v -> Right v
        Nothing -> Left (show sp ++ ": missing " ++ name ++ " for " ++ prettyType t)
    -- The source location only occurs in the failure branches. Give it
    -- a concrete type so the diagnostic always uses the Span renderer.
    choose :: Span -> String -> Type -> Either String String
    choose _ "toInteger" _ = Right "id"
    choose _ "negate" (TFun (TCon "Integer") _) = Right "\0io:integerNegate"
    choose sp "negate" (TFun ty _) = if isRatio ty then ratioMethod sp ty "ratioNegative" else Right "negate"
    choose _ "abs" (TFun (TCon "Integer") _) = Right "\0io:integerAbs"
    choose sp "abs" (TFun ty _) = if isRatio ty then ratioMethod sp ty "ratioAbs" else Right "\0io:scalarAbs"
    choose sp n ty | isRatio ty = case lookup n [("literal","ratioInt"),("fromIntegral","ratioInt"),
                       ("+","ratioPlus"),("-","ratioMinus"),("*","ratioTimes"),("/","ratioDivide")] of
      Just method -> ratioMethod sp ty method
      Nothing -> Left (show sp ++ ": unsupported Ratio operation '" ++ n ++ "'")
    choose _ "/" _ = Right "/"
    choose _ "literal" (TCon "Double") = Right "Double"
    -- A generalized local RealFloat helper can be checked before its
    -- caller fixes a precision. Keep zero in the floating representation
    -- so equality and signed-zero tests see the same domain as the input.
    choose _ "literal" (TVar v) | fractionalId v = Right "Double"
    choose _ "literal" (TRigid v) | fractionalId v = Right "Double"
    choose _ "literal" (TCon "Float") = Right "Float"
    choose _ "literal" _ = Right "literal"
    choose _ "fraction" (TCon "Float") = Right "Float"
    choose _ "fraction" _ = Right "fraction"
    choose _ "fromIntegral" (TCon "Float") = Right "intToFloat"
    choose _ "fromIntegral" (TCon "Int") = Right "id"
    choose _ "fromIntegral" (TCon "Integer") = Right "id"
    choose _ "fromIntegral" _ = Right "fromIntegral"
    choose sp n (TFun arg _) | n `elem` ["print","show","shows","==","/=","<",">","<=",">="] =
      if functional arg then Left (show sp ++ ": no instance for '" ++ n ++ "' on a function type")
      else if n `elem` ["print","show","shows"] && structured arg
        then Right ("\0%" ++ (if n == "print" then "p" else if n == "shows" then "s" else "v") ++ shape arg)
        else Right n
    choose sp n t | n `elem` monoidMethods =
      let item = case (n,t) of
            ("mconcat",TFun _ r) -> r
            ("mempty",_) -> t
            (_,TFun a _) -> a
            _ -> t
          method empty append many = if n == "mempty" then empty else if n == "mconcat" then many else append
      in case item of
        TList _ -> Right (method "[]" "++" "concat")
        TCon "Text" -> Right ("\0io:" ++ method "textEmpty" "textAppend" "textConcat")
        TCon "ByteString" -> Right ("\0io:" ++ method "bytesEmpty" "bytesAppend" "bytesConcat")
        _ -> Left (show sp ++ ": cannot select Monoid instance for '" ++ prettyType item ++ "'")
    choose _ n (TCon "Integer") = case lookup n [("+","Add"),("-","Sub"),("*","Mul"),("^","Pow"),("quot","Quot"),("rem","Rem"),("div","Div"),("mod","Mod")] of
      Just suffix -> Right ("\0io:integer" ++ suffix)
      Nothing -> Right n
    choose _ n _ | n `elem` ["div","mod","quot","rem"] = Right n
    choose _ n t | n `elem` ["+","-","*","^"] = case t of
      TCon "Int" -> Right n
      _ -> Right ("num" ++ n)
    choose sp n (TFun arg _) =
      let item = case arg of
            TApp (TCon "Ptr") a -> a
            _ -> arg
      in case item of
        TCon "Double" -> Right (n ++ "Double")
        TCon "Int" -> Right (n ++ "Byte")
        TCon t -> case lookup (methodName t n) own of
          Just target -> Right target
          Nothing -> Left (show sp ++ ": no Storable method " ++ n ++ " for " ++ t)
        _ -> Left (show sp ++ ": ambiguous Storable method " ++ n ++ "; annotate the pointer type")
    choose sp n _ = Left (show sp ++ ": cannot specialize " ++ n)

    functional (TFun _ _) = True
    functional (TList x) = functional x
    functional (TTuple xs) = any functional xs
    functional _ = False
    structured (TList _) = True
    structured (TTuple _) = True
    structured _ = False
    -- A prefix descriptor distinguishes String from other lists even if
    -- there is no head to inspect. Tuple arities are bounded by the ABI.
    shape (TList (TCon "Char")) = "s"
    shape (TList t) = 'l' : shape t
    shape (TTuple []) = "."
    shape (TTuple ts) =
      let n = length ts
      in (if n < 10 then show n else "t" ++ show n ++ ":") ++ concatMap shape ts
    shape _ = "."
