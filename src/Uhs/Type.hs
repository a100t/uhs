-- Hindley-Milner type inference for renamed and fixity-resolved modules.
--
-- TypeInfo is keyed by the unique names produced by Uhs.Ren.  Constructors
-- retain their source names.  The checker deliberately uses association lists
-- throughout so that it remains usable by MicroHs.

module Uhs.Type where

import Uhs.Ast
import Uhs.SrcLoc
import Uhs.Index
import Uhs.Pass
import Uhs.Ren (RenTable, NameInfo(..), NameScope(..), patBinders)
import Uhs.Parse (exprSpan)

-- Types and schemes ---------------------------------------------------------

data Type
  = TVar Int
  | TRigid Int                 -- skolem used while checking a signature
  | TCon String
  | TApp Type Type
  | TFun Type Type
  | TTuple [Type]
  | TList Type

data Scheme = Scheme [Int] Type

-- | Inferred module bindings.  Names are unique internal names where Ren has
-- assigned one; use the RenTable to recover their original source names.
data TypeInfo = TypeInfo [(String, Scheme)]

typeBindings :: TypeInfo -> [(String, Scheme)]
typeBindings (TypeInfo bs) = bs

lookupType :: String -> TypeInfo -> Maybe Scheme
lookupType n (TypeInfo bs) = lookup n bs

-- Equality and ordering are polymorphic, so syntax alone cannot justify
-- replacing a comparison with a machine integer comparison.
intFunctionArity :: Scheme -> Int
intFunctionArity (Scheme [] ty) = count 0 ty
  where
    count n (TFun (TCon "Int") rest) = count (n+1) rest
    count n (TCon "Int") = n
    count _ _ = 0
intFunctionArity _ = 0

instance Show Type where
  showsPrec _ t = showString (prettyType t)

instance Show Scheme where
  showsPrec _ s = showString (prettyScheme s)

instance Show TypeInfo where
  showsPrec _ (TypeInfo bs) = showString (unlines (map showBinding bs))
    where showBinding (n, s) = n ++ " :: " ++ prettyScheme s

tInt, tChar, tDouble, tBool, tUnit, tString :: Type
tInt = TCon "Int"
tChar = TCon "Char"
tDouble = TCon "Double"
tBool = TCon "Bool"
tUnit = TTuple []
tString = TList tChar

tIO :: Type -> Type
tIO a = TApp (TCon "IO") a

tRatio :: Type
tRatio = TApp (TCon "#Uhs.Ratio.Ratio") (TCon "Integer")

isRatio :: Type -> Bool
isRatio (TApp (TCon "#Uhs.Ratio.Ratio") _) = True
isRatio _ = False

-- A stable, readable rendering.  String is used for [Char].
prettyScheme :: Scheme -> String
prettyScheme (Scheme qs t) =
  let vs = freeVarsType t
      usedQs = filter (\q -> q `elem` vs) qs
      names = zip vs typeVarNames
      body = prettyWith names 0 t
  in if null usedQs
     then body
     else "forall " ++ unwords (map (nameOf names) usedQs) ++ ". " ++ body
  where
    nameOf names v = case lookup v names of
      Just n -> n
      Nothing -> "t" ++ show v

prettyType :: Type -> String
prettyType t =
  let names = zip (freeVarsType t) typeVarNames
  in prettyWith names 0 t

typeVarNames :: [String]
typeVarNames = map (: []) ['a' .. 'z'] ++ map suffixed [1 ..]
  where suffixed i = 'a' : show i

prettyWith :: [(Int, String)] -> Int -> Type -> String
prettyWith names p t = case t of
  TVar v -> varName v
  TRigid v -> varName v
  TCon n -> n
  TList a -> case a of
    TCon "Char" -> "String"
    _ -> "[" ++ prettyWith names 0 a ++ "]"
  TTuple as -> "(" ++ joinComma (map (prettyWith names 0) as) ++ ")"
  TFun a b -> parens (p > 0)
    (prettyWith names 1 a ++ " -> " ++ prettyWith names 0 b)
  TApp _ _ -> parens (p > 1) (unwords (prettySpine t))
  where
    varName v = case lookup v names of
      Just n -> n
      Nothing -> "t" ++ show v
    parens True s = "(" ++ s ++ ")"
    parens False s = s
    prettySpine (TApp f a) = prettySpine f ++ [prettyWith names 2 a]
    prettySpine x = [prettyWith names 2 x]

joinComma :: [String] -> String
joinComma [] = ""
joinComma [x] = x
joinComma (x : xs) = x ++ ", " ++ joinComma xs

joinDot :: [String] -> String
joinDot [] = ""
joinDot [x] = x
joinDot (x : xs) = x ++ "." ++ joinDot xs

leafName :: [String] -> String
leafName [] = ""
leafName [x] = x
leafName (_ : xs) = leafName xs

-- Inference state ----------------------------------------------------------

type Subst = Index Type
type TypeEnv = [(String, Scheme)]

data Alias = Alias [String] HsType

-- A use records where a method must be replaced. Requirements keep its
-- receiver open during inference. Local dictionaries feed the next pass.
data Requirement = NeedType Type | NeedConstructor Type
data Evidence = Evidence
  { overloadNumbers :: Bool
  , methodUses :: [(Span,String,Type)]
  , requirements :: [Requirement]
  , localContexts :: [(String,String)]
  , localInts :: TypeEnv
  }

emptyEvidence :: Bool -> Evidence
emptyEvidence numbers = Evidence numbers [] [] [] []

data S = S Int Subst [(String, Int)] [(String, Alias)] RenTable Evidence

type TI a = Pass S a

evidenceOf :: S -> Evidence
evidenceOf (S _ _ _ _ _ ev) = ev

updateEvidence :: (Evidence -> Evidence) -> TI ()
updateEvidence f = modify (\(S i sub ks as ns ev) -> S i sub ks as ns (f ev))

failAt :: Span -> String -> TI a
failAt sp msg = abort (show sp ++ ": " ++ msg)

freshVar :: TI Type
freshVar = do
  v <- freshId
  pure (TVar v)

freshId :: TI Int
freshId = Pass (\(S n sub ks as names ev) -> Right (n, S (n + 1) sub ks as names ev))

getSubst :: TI Subst
getSubst = inspect (\(S _ sub _ _ _ _) -> sub)

putSubst :: Subst -> TI ()
putSubst sub = modify (\(S n _ ks as names ev) -> S n sub ks as names ev)

getKinds :: TI [(String, Int)]
getKinds = inspect (\(S _ _ ks _ _ _) -> ks)

putKinds :: [(String, Int)] -> TI ()
putKinds ks = modify (\(S n sub _ as names ev) -> S n sub ks as names ev)

getAliases :: TI [(String, Alias)]
getAliases = inspect (\(S _ _ _ as _ _) -> as)

putAliases :: [(String, Alias)] -> TI ()
putAliases as = modify (\(S n sub ks _ names ev) -> S n sub ks as names ev)

noSpan :: Span
noSpan = Span (Pos 0 0) (Pos 0 0)

initialKinds :: [(String, Int)]
initialKinds =
  [ ("Int", 0), ("Char", 0), ("Double", 0), ("Bool", 0)
  , ("Float",0), ("Integer",0), ("Rational",0)
  , ("String", 0), ("IO", 1), ("ReadS",1)
  , ("Ptr",1), ("Chan",1), ("MVar",1), ("Word8",0), ("Handle",0), ("ThreadId",0)
  , ("IORef",1), ("IOError",0), ("IOException",0), ("SomeException",0), ("FilePath",0), ("ShowS",0)
  , ("CString",0), ("CInt",0), ("CDouble",0)
  , ("Text",0), ("ByteString",0)
  , ("CallStack",0), ("HasCallStack",0), ("ProcessHandle",0)
  ]

initialAliases :: [(String, Alias)]
initialAliases =
  [("String", Alias [] (HTList noSpan (HTCon noSpan "Char"))),
   ("FilePath", Alias [] (HTCon noSpan "String")),
   ("ReadS", Alias ["a"] (HTFun noSpan (HTCon noSpan "String") (HTList noSpan (HTTuple noSpan [HTVar noSpan "a",HTCon noSpan "String"])))),
   ("IOException", Alias [] (HTCon noSpan "IOError")),
   ("CInt", Alias [] (HTCon noSpan "Int")),
   ("CDouble", Alias [] (HTCon noSpan "Double")),
   ("ShowS", Alias [] (HTFun noSpan (HTCon noSpan "String") (HTCon noSpan "String"))),
   ("Word8", Alias [] (HTCon noSpan "Int"))]

-- | Infer all value bindings and data constructors in a renamed module.
-- Operator chains must already have been handled by Uhs.Fixity.
inferModule :: HsModule -> Either String TypeInfo
inferModule = inferWithNames []

inferWithNames :: RenTable -> HsModule -> Either String TypeInfo
inferWithNames names (HsModule _ _ _ _ ds) =
  case runPass action (S 1000 Vacant initialKinds initialAliases names (emptyEvidence False)) of
    Left err -> Left err
    Right (info, _) -> Right info
  where
    action = do
      (bs, _) <- inferGroup builtinEnv ds
      pure (TypeInfo bs)

-- Substitution and unification --------------------------------------------

validateEntry :: S -> RenTable -> TypeEnv -> String -> Either String ()
validateEntry state table env n = case (lookup n table,lookup n env) of
  (Just (NameInfo _ _ sp _),Just scheme) -> case runPass (check scheme sp) state of
    Left err -> Left (err ++ "\nhelp: main must be an IO action")
    Right _ -> Right ()
  _ -> Left "missing type for main"
  where
    check scheme sp = do
      ty <- instantiate scheme
      r <- freshVar
      unifyAt sp ty (tIO r)

applySubst :: Subst -> Type -> Type
applySubst sub t = case t of
  TVar v -> case findId v sub of
    Just t' -> applySubst sub t'
    Nothing -> t
  TRigid _ -> t
  TCon _ -> t
  TApp f a -> case applySubst sub f of
    TCon "[]" -> TList (applySubst sub a)
    TApp (TCon "(,)") x -> TTuple [x,applySubst sub a]
    TApp (TCon "(->)") x -> TFun x (applySubst sub a)
    g -> TApp g (applySubst sub a)
  TFun a b -> TFun (applySubst sub a) (applySubst sub b)
  TTuple as -> TTuple (map (applySubst sub) as)
  TList a -> TList (applySubst sub a)

-- Structural equality is only used to avoid a trivial self-substitution.
instance Eq Type where
  TVar a == TVar b = a == b
  TRigid a == TRigid b = a == b
  TCon a == TCon b = a == b
  TApp f a == TApp g b = f == g && a == b
  TFun a b == TFun c d = a == c && b == d
  TTuple as == TTuple bs = as == bs
  TList a == TList b = a == b
  _ == _ = False

applyScheme :: Subst -> Scheme -> Scheme
-- Quantified variables are fresh, unbound IDs. Uses instantiate them
-- (and signature checks skolemise them), never binding their original IDs.
applyScheme sub (Scheme qs t) = Scheme qs (applySubst sub t)

currentType :: Type -> TI Type
currentType t = do
  sub <- getSubst
  pure (applySubst sub t)

unifyAt :: Span -> Type -> Type -> TI ()
unifyAt sp a b = do
  sub <- getSubst
  unifyTypes sp (applySubst sub a) (applySubst sub b)

unifyTypes :: Span -> Type -> Type -> TI ()
unifyTypes sp a b = case (a, b) of
  (TVar v, t) -> bindVar sp v t
  (t, TVar v) -> bindVar sp v t
  (TRigid v, TRigid w) ->
    if v == w then pure () else mismatch sp a b
  (TCon n, TCon m) ->
    if n == m then pure () else mismatch sp a b
  (TFun x y, TFun u v) -> do
    unifyAt sp x u
    unifyAt sp y v
  (TApp f x, TApp g y) -> do
    unifyAt sp f g
    unifyAt sp x y
  (TTuple xs, TTuple ys) ->
    if length xs == length ys
    then unifyMany sp xs ys
    else mismatch sp a b
  (TList x, TList y) -> unifyAt sp x y
  (TList x, TApp f y) -> unifyAt sp f (TCon "[]") >> unifyAt sp x y
  (TApp f x, TList y) -> unifyAt sp f (TCon "[]") >> unifyAt sp x y
  (TTuple [x,y], TApp f z) -> unifyAt sp f (TApp (TCon "(,)") x) >> unifyAt sp y z
  (TApp f z, TTuple [x,y]) -> unifyAt sp f (TApp (TCon "(,)") x) >> unifyAt sp z y
  (TFun x y, TApp f z) -> unifyAt sp f (TApp (TCon "(->)") x) >> unifyAt sp y z
  (TApp f z, TFun x y) -> unifyAt sp f (TApp (TCon "(->)") x) >> unifyAt sp z y
  _ -> mismatch sp a b

unifyMany :: Span -> [Type] -> [Type] -> TI ()
unifyMany _ [] [] = pure ()
unifyMany sp (x : xs) (y : ys) = do
  unifyAt sp x y
  unifyMany sp xs ys
unifyMany sp _ _ = failAt sp "internal tuple arity mismatch"

bindVar :: Span -> Int -> Type -> TI ()
bindVar sp v t
  | t == TVar v = pure ()
  | occurs v t = failAt sp ("occurs check failed: 't" ++ show v ++
                            "' occurs in '" ++ prettyType t ++ "'")
  | eqId v = case t of
      TVar w | w < 1000000000 -> bindVar sp w (TVar v)
      TRigid w | not (eqId w || enumId w) -> mismatch sp aEq t
      _ | hasFunction t -> failAt sp "no Eq instance for function types"
      _ -> store
  | enumId v = case t of
      TVar w | numericId w -> do
        bindVar sp w tInt
        bindVar sp v tInt
      TVar w | not (enumId w) -> bindVar sp w (TVar v)
      TVar _ -> store
      TRigid w | enumId w -> store
      TCon n -> do
        kinds <- getKinds
        if n `elem` ["Int","Char","Bool"] || any (\(k,_) -> k == enumKey n) kinds
          then store else invalidEnum
      _ -> invalidEnum
  | integralId v = case t of
      TVar w | fractionalId w -> mismatch sp tInt t
      TVar w | not (integralId w) -> bindVar sp w (TVar v)
      TVar _ -> store
      TCon "Int" -> store
      TCon "Integer" -> store
      _ -> mismatch sp tInt t
  | fractionalId v = case t of
      TVar w | integralId w -> mismatch sp tDouble tInt
      TVar w | not (fractionalId w) -> bindVar sp w (TVar v)
      TVar w | realFloatId v && not (realFloatId w) -> bindVar sp w (TVar v)
      TVar _ -> store
      TRigid w | fractionalId w && (not (realFloatId v) || realFloatId w) -> store
      TCon "Float" -> store
      TCon "Double" -> store
      TApp (TCon "#Uhs.Ratio.Ratio") a | not (realFloatId v) -> bindRatio a
      _ -> mismatch sp tDouble t
  | numericId v = case t of
      TVar w | fractionalId w || integralId w -> store
      TVar w | not (numericId w) -> bindVar sp w (TVar v)
      TVar _ -> store
      TRigid w | numericId w -> store
      TCon "Double" -> store
      TCon "Float" -> store
      TCon "Int" -> store
      TCon "Integer" -> store
      TApp (TCon "#Uhs.Ratio.Ratio") a -> bindRatio a
      _ -> mismatch sp tInt t
  | otherwise = store
  where
    aEq = TCon "Eq a"
    hasFunction (TFun _ _) = True
    hasFunction (TList x) = hasFunction x
    hasFunction (TTuple ts) = any hasFunction ts
    hasFunction _ = False
    invalidEnum = failAt sp ("no Enum instance for '" ++ prettyType t ++ "'")
    bindRatio a = do
      i <- freshId
      unifyAt sp (TVar (integralBase+i)) a
      store
    store = do
      sub <- getSubst
      putSubst (putId v t sub)

-- Keep constrained variables in a disjoint range, including across
-- generalisation and instantiation. They can only bind to numeric types.
numericId :: Int -> Bool
numericId n = n >= 1000000000 && n < eqBase

integralBase :: Int
integralBase = 1100000000

integralId :: Int -> Bool
integralId n = n >= integralBase && n < fractionalBase

fractionalBase :: Int
fractionalBase = 1200000000

fractionalId :: Int -> Bool
fractionalId n = n >= fractionalBase && n < eqBase

-- Floating-point primitives require a binary floating representation;
-- division and fromRational also admit exact ratios.
realFloatBase :: Int
realFloatBase = 1300000000

realFloatId :: Int -> Bool
realFloatId n = n >= realFloatBase && n < eqBase

eqBase :: Int
eqBase = 1500000000

eqId :: Int -> Bool
eqId n = n >= eqBase && n < enumBase

enumBase :: Int
enumBase = 2000000000

enumId :: Int -> Bool
enumId n = n >= enumBase

enumKey :: String -> String
enumKey name = "\0enum:" ++ name

numericVar :: TI Type
numericVar = do
  n <- freshId
  pure (TVar (1000000000+n))

remember :: Span -> String -> Type -> TI ()
remember sp name ty = updateEvidence (\ev ->
  if overloadNumbers ev || needsEvidence name || not (null (methodUses ev))
    then ev { methodUses = (sp,name,ty):methodUses ev, requirements = hold (requirements ev) }
    else ev)
  where
    -- Only the receiver of a pending method is monomorphic. Retain its
    -- variable until the enclosing call (or signature) supplies the type.
    hold held = case ty of
      TFun _ (TFun _ (TFun (TApp m _) _)) | name == "foldr" -> NeedConstructor m:held
      TFun (TApp m _) _ | name `elem` ["null","length","\0io:toList"] -> NeedConstructor m:held
      _ | isEffect name -> NeedConstructor (actionConstructor ty) : NeedType (effectParameter name ty) : held
      TFun _ result | name == "toEnum" -> NeedType result:held
      TFun arg _ | name == "fromEnum" -> NeedType arg:held
      TFun arg _ | name == "\0io:%" -> NeedType arg:held
      _ | name `elem` ["minBound","maxBound","\0integerRange"] -> NeedType ty:held
      -- A product of Num dictionaries is just as polymorphic as one.
      -- Holding the whole recursive type would unify the helper's given
      -- dictionary with concrete uses outside its lexical scope.
      _ | take 8 name == "\0q:@num:" -> held
      _ | take 8 name == "\0q:@ctx:" -> if numericOnly (drop 3 name) then held else NeedType ty:held
      _ | isValueConstraint name -> case argumentAt (takeWhile (/= '\0') (drop 8 name)) ty of
        Just arg -> NeedType arg:held
        Nothing -> held
      _ | isActionMethod name -> NeedConstructor (actionConstructor ty):held
      _ | take 8 name `elem` ["\0q:@act:","\0q:@cls:"] -> case argumentAt (takeWhile (/= ':') (drop 8 name)) ty of
        Just m -> (if take 8 name == "\0q:@act:" then NeedConstructor m else NeedType m):held
        Nothing -> held
      TFun _ (TFun (TFun e _) _) | name == "\0io:catch" -> NeedType e:held
      TFun (TFun e _) _ | name == "\0io:Handler" -> NeedType e:held
      TFun _ (TApp _ (TApp (TApp _ e) _)) | name == "\0io:try" -> NeedType e:held
      TFun e _ | name == "\0io:throwIO" || name == "\0io:throw" -> NeedType e:held
      _ | isReflection name -> NeedType ty:held
      _ | isClassMethod name -> NeedType (methodReceiver name ty):held
      TFun receiver _ | name `elem` ["peek","poke","peekElemOff","pokeElemOff","sizeOf","alignment"] -> NeedType receiver:held
      _ -> held

monoidMethods :: [String]
monoidMethods = ["mempty","mappend","mconcat","<>"]

needsEvidence :: String -> Bool
needsEvidence n = isClassMethod n || isGiven n || isQualifiedFunction n || n `elem` monoidMethods || isReflection n || isEffect n || n `elem` ["\0io:toList","\0io:%","showList","foldr","minBound","maxBound","\0integerRange"] ||
  isStackPrimitive n || isActionMethod n || n `elem` ["\0io:bigLiteral","show","shows","showsPrec","print","==","/=","<",">","<=",">=","compare","min","max","toInteger","fromInteger","fromRational","negate","abs","null","length","fromEnum","toEnum","encodeFloat"]

-- Higher-kinded methods all return m a. Keep m monomorphic until the
-- enclosing signature or use fixes it; a and the other arguments stay free.
actionConstructor :: Type -> Type
actionConstructor (TFun _ r) = actionConstructor r
actionConstructor (TList _) = TCon "[]"
actionConstructor (TTuple [x,_]) = TApp (TCon "(,)") x
actionConstructor (TApp m _) = m
actionConstructor t = t

isActionMethod :: String -> Bool
isActionMethod n = take 10 n == "\0class:hk:" || n `elem` ["return","pure",">>=",">>","fmap","<$>","<*>","fail","mapM","\0io:lift","\0io:forM","\0io:liftA2","\0io:ap","\0io:empty","\0io:<|>","\0io:mzero","\0io:mplus"]

isReflection :: String -> Bool
isReflection ('\0':'i':'o':':':n) = n `elem` ["typeOf","cast","toException","fromException","displayException","throwIO","throw","catch","try","Handler"]
isReflection _ = False

isStackPrimitive :: String -> Bool
isStackPrimitive n = n `elem` ["\0io:callStack","\0io:prettyCallStack","\0io:traceStack"]

-- The environment, state or log is determined by the selected monad. Keep
-- this equation pending until the enclosing bind or signature has fixed m.
effectFamily :: String -> String
effectFamily n
  | n `elem` ["ask","asks","reader","local"] = "MonadReader"
  | n `elem` ["get","gets","put","modify","modify'","state"] = "MonadState"
  | n `elem` ["tell","listen","censor","writer"] = "MonadWriter"
  | otherwise = ""

isEffect :: String -> Bool
isEffect ('\0':'i':'o':':':n) = not (null (effectFamily n))
isEffect _ = False

effectParameter :: String -> Type -> Type
effectParameter key ty = case (drop 4 key,ty) of
  ("writer",TFun (TTuple [_,w]) _) -> w
  ("listen",TFun _ (TApp _ (TTuple [_,w]))) -> w
  ("put",TFun s _) -> s
  ("tell",TFun w _) -> w
  (_,TFun (TFun r _) _) -> r
  (_,TApp _ r) -> r
  _ -> ty

effectKey :: String -> String -> String
effectKey cls name = "\0effect:" ++ cls ++ ":" ++ name

checkEffects :: TI ()
checkEffects = do
  uses <- inspect (methodUses . evidenceOf)
  mapM_ check uses
  where
    check (sp,key,t) | isEffect key = do
      ty <- currentType t
      expected <- required sp (effectFamily (drop 4 key)) (actionConstructor ty)
      unifyAt sp (effectParameter key ty) expected
    check _ = pure ()
    required sp cls m = case m of
      TApp (TApp (TCon "#Control.Monad.Reader.ReaderT") r) base ->
        if cls == "MonadReader" then pure r else required sp cls base
      TApp (TApp (TCon "#Control.Monad.Writer.WriterT") w) base | cls == "MonadWriter" -> pure w
      TApp (TCon k) x | cls == "MonadState" && k `elem` ["#Control.Monad.State.State","#Control.Monad.State.Strict.State"] -> pure x
      TCon name -> do
        aliases <- getAliases
        case lookup (effectKey cls name) aliases of
          Just (Alias [] param) -> convertType [] [] param
          _ -> failAt sp ("no " ++ cls ++ " instance for " ++ name)
      _ -> failAt sp ("cannot determine " ++ cls ++ " for " ++ prettyType m)

isClassMethod :: String -> Bool
isClassMethod ('\0':'c':'l':'a':'s':'s':':':_) = True
isClassMethod _ = False

classPosition :: String -> String
classPosition key = case take 3 (drop 7 key) of
  p | p `elem` ["[]:","ra:","rs:","rv:","hk:","r2:"] -> p
  _ -> ""

-- Value constraints share the same argument-path encoding and lifetime.
valueConstraints :: [(String,String)]
valueConstraints = [("Eq","@equ:"),("Ord","@ord:"),("Monoid","@mon:"),
                    ("Semigroup","@sem:"),("Show","@sho:"),("Foldable","@fld:")]

isValueConstraint :: String -> Bool
isValueConstraint ('\0':'q':':':family) = take 5 family `elem` map snd valueConstraints
isValueConstraint _ = False

classFamily :: String -> String
classFamily n = reverse (dropWhile (/= ':') (reverse (if classPosition n == "" then drop 7 n else drop 10 n)))

methodReceiver :: String -> Type -> Type
methodReceiver key (TFun x y) = case (classPosition key,x,y) of
  ("[]:",TList a,_) -> a
  ("ra:",_,TApp _ a) -> a
  ("rs:",_,TList (TTuple [a,_])) -> a
  ("rv:",_,_) -> y
  ("r2:",_,TFun a _) -> a
  _ -> x
methodReceiver _ x = x

-- Paths into a signature let an Ord constraint refer to a nested key
-- (e.g. Map k v, [Set a], or the result of a mapping function). They are
-- interpreted after instantiation, before the key type is generalized.
argumentAt :: String -> Type -> Maybe Type
argumentAt [] t = Just t
argumentAt ('x':p) (TFun x _) = argumentAt p x
argumentAt ('y':p) (TFun _ y) = argumentAt p y
argumentAt ('f':p) (TApp f _) = argumentAt p f
argumentAt ('f':p) (TList _) = argumentAt p (TCon "[]")
argumentAt ('f':p) (TTuple [x,_]) = argumentAt p (TApp (TCon "(,)") x)
argumentAt ('f':p) (TFun x _) = argumentAt p (TApp (TCon "(->)") x)
argumentAt ('a':p) (TApp _ a) = argumentAt p a
-- Substitution normalizes ([] a) to TList a. Both the constructor path
-- above and the argument path must survive that normalization.
argumentAt ('a':p) (TList a) = argumentAt p a
argumentAt ('a':p) (TTuple [_,x]) = argumentAt p x
argumentAt ('a':p) (TFun _ x) = argumentAt p x
argumentAt ('l':p) (TList a) = argumentAt p a
argumentAt (i:p) (TTuple xs) = case lookup i (zip ['0'..'9'] xs) of
  Just x -> argumentAt p x
  Nothing -> Nothing
argumentAt _ _ = Nothing

-- Each independent numeric variable needs its own dictionary. Reuse the
-- same right-nested product as explicit constraints. In particular, a
-- counter's default type says nothing about an accumulator's precision.
numericFamily :: Scheme -> Maybe String
numericFamily (Scheme qs ty) = case paths of
  [] -> Nothing
  _ -> Just (foldr1 (\a b -> "@ctx:" ++ a ++ "|" ++ b) paths)
  where paths = ["@num:" ++ p | v <- qs,numericId v,not (fractionalId v || integralId v),
                              Just p <- [variablePath v ty]]

numericOnly :: String -> Bool
numericOnly family
  | take 10 family == "@ctx:@num:" = numericOnly (drop 1 (dropWhile (/= '|') family))
  | otherwise = take 5 family == "@num:"

variablePath :: Int -> Type -> Maybe String
variablePath = locate
  where
    locate v (TVar w) | v == w = Just ""
    locate v (TFun x y) = branch v 'y' y 'x' x
    locate v (TApp f x) = branch v 'a' x 'f' f
    locate v (TList t) = fmapPath 'l' (locate v t)
    locate v (TTuple ts) = case [i:p | (i,t) <- zip ['0'..'9'] ts,Just p <- [locate v t]] of
      p:_ -> Just p
      [] -> Nothing
    locate _ _ = Nothing
    fmapPath _ Nothing = Nothing
    fmapPath c (Just p) = Just (c:p)
    branch v c x d y = case locate v x of
      Just p -> Just (c:p)
      Nothing -> fmapPath d (locate v y)

-- Discover the requirements on a free constructor (e.g. m in the inferred
-- type of a sequencing combinator). Explicitly signed definitions use the
-- stronger skolem check; never infer an extra constraint on a skolem.
actionRequirements :: S -> [(Int,String)]
actionRequirements (S _ sub _ _ _ ev) = concatMap required (methodUses ev)
  where
    -- Keep a forwarded constraint on the helper that needs it. Otherwise
    -- a later polymorphic caller can fix the helper's still-open variable
    -- to a skolem and leave a free reference to the caller's dictionary.
    required (_,n,t)
      | isActionMethod n = [(v,n) | TVar v <- [applySubst sub (actionConstructor t)]]
      | take 8 n == "\0q:@act:" =
          let family = takeWhile (/= '\0') (drop 8 n)
              path = takeWhile (/= ':') family
              cls = drop (length path + 1) family
              op = lookup cls [("Functor","fmap"),("Applicative","pure"),("Monad",">>="),
                               ("MonadFail","fail"),("Alternative","\0io:empty"),("MonadPlus","\0io:mzero")]
          in [(v,maybe ("\0class:hk:" ++ cls) id op) | Just (TVar v) <- [argumentAt path (applySubst sub t)]]
      | isClassMethod n = [(v,"@cls:" ++ classFamily n) | TVar v <- [methodReceiver n (applySubst sub t)]]
      | take 8 n == "\0q:@cls:" =
          let family = takeWhile (/= '\0') (drop 8 n)
              path = takeWhile (/= ':') family
          in [(v,"@cls:" ++ drop (length path + 1) family) | Just (TVar v) <- [argumentAt path (applySubst sub t)]]
      | n == "foldr" = [(v,"@fld:") | TFun _ (TFun _ (TFun (TApp (TVar v) _) _)) <- [applySubst sub t]]
      | n `elem` ["null","length","\0io:toList"] = [(v,"@fld:") | TFun (TApp (TVar v) _) _ <- [applySubst sub t]]
      | isValueConstraint n =
          [(v,take 5 (drop 3 n)) | Just (TVar v) <- [argumentAt (takeWhile (/= '\0') (drop 8 n)) (applySubst sub t)]]
      | otherwise = []

inferredAction :: [(Int,String)] -> Scheme -> Maybe String
inferredAction requirements (Scheme qs ty) = case uniqueInts [v | (v,_) <- requirements,v `elem` qs] of
  [v] -> case variablePath v ty of
    Just path -> case uniqueNames [n | (u,n) <- requirements,u == v] of
      [tag] | take 5 tag == "@cls:" -> Just ("@cls:" ++ path ++ ":" ++ drop 5 tag)
      [tag] | take 1 tag == "@" -> Just (tag ++ path)
      tags | all (\n -> take 1 n /= "@") tags -> Just (families path tags)
      _ -> Nothing
    Nothing -> Nothing
  _ -> Nothing
  where
    -- Alternative and Monad are independent constraints. A choice between
    -- two actions containing binds does not imply a MonadPlus instance.
    families path ns =
      let action c = "@act:" ++ path ++ ":" ++ c
          both a b = "@ctx:" ++ action a ++ "|" ++ action b
          plus = any (\n -> n `elem` ["\0io:mplus","\0io:mzero"]) ns
          alt = any (\n -> n `elem` ["\0io:<|>","\0io:empty"]) ns
          monad = any (\n -> n `elem` ["return",">>=",">>","mapM","\0io:ap","\0io:forM"]) ns
          bindClass = if "fail" `elem` ns then "MonadFail" else "Monad"
          custom = uniqueNames [classFamily n | n <- ns,isClassMethod n]
      in if not (null custom) then foldr1 (\a b -> "@ctx:" ++ a ++ "|" ++ b) (map action custom)
         else if plus && "fail" `elem` ns then both "MonadPlus" "MonadFail"
         else if plus then action "MonadPlus"
         else if alt && (monad || "fail" `elem` ns) then both bindClass "Alternative"
         else if alt then action "Alternative"
         else if all (\n -> n `elem` ["fmap","<$>"]) ns then action "Functor"
         else if all (\n -> n `elem` ["fmap","<$>","pure","<*>","\0io:liftA2"]) ns then action "Applicative"
         else action bindClass

isGiven :: String -> Bool
isGiven ('\0':'e':'v':':':_) = True
isGiven _ = False

isQualifiedFunction :: String -> Bool
isQualifiedFunction ('\0':'q':':':_) = True
isQualifiedFunction _ = False

numericLiteral :: Span -> TI Type
numericLiteral sp = literalType sp "literal" 1000000000 tInt

fractionLiteral :: Span -> TI Type
fractionLiteral sp = literalType sp "fraction" realFloatBase tDouble

literalType :: Span -> String -> Int -> Type -> TI Type
literalType sp name base fallback = do
  overloaded <- inspect (overloadNumbers . evidenceOf)
  if not overloaded then pure fallback else do
    i <- freshId
    let t = TVar (base+i)
    remember sp name t
    pure t

occurs :: Int -> Type -> Bool
occurs v t = case t of
  TVar w -> v == w
  TRigid _ -> False
  TCon _ -> False
  TApp f a -> occurs v f || occurs v a
  TFun a b -> occurs v a || occurs v b
  TTuple as -> any (occurs v) as
  TList a -> occurs v a

mismatch :: Span -> Type -> Type -> TI a
mismatch sp a b = failAt sp ("type mismatch: cannot unify '" ++ prettyType a ++
                             "' with '" ++ prettyType b ++ "'")

-- Free variables, instantiation and generalisation ------------------------

freeVarsType :: Type -> [Int]
freeVarsType t = case t of
  TVar v -> [v]
  TRigid v -> [v]
  TCon _ -> []
  TApp f a -> unionVars (freeVarsType f) (freeVarsType a)
  TFun a b -> unionVars (freeVarsType a) (freeVarsType b)
  TTuple as -> foldr (unionVars . freeVarsType) [] as
  TList a -> freeVarsType a

unionVars :: [Int] -> [Int] -> [Int]
unionVars xs ys = xs ++ filter (\y -> not (y `elem` xs)) ys

freeVarsScheme :: Scheme -> [Int]
freeVarsScheme (Scheme qs t) = filter (\v -> not (v `elem` qs)) (freeVarsType t)

freeVarsEnv :: TypeEnv -> [Int]
freeVarsEnv = concatMap (freeVarsScheme . snd)

instantiate :: Scheme -> TI Type
instantiate (Scheme qs t) = do
  fresh <- mapM freshFor qs
  pure (replaceVars (zip qs fresh) t)
  where
    freshFor v | enumId v = fmap (\n -> TVar (enumBase+n)) freshId
               | eqId v = fmap (\n -> TVar (eqBase+n)) freshId
               | realFloatId v = fmap (\n -> TVar (realFloatBase+n)) freshId
               | fractionalId v = fmap (\n -> TVar (fractionalBase+n)) freshId
               | integralId v = fmap (\n -> TVar (integralBase+n)) freshId
               | numericId v = numericVar
               | otherwise = freshVar

replaceVars :: [(Int, Type)] -> Type -> Type
replaceVars ren t = case t of
  TVar v -> case lookup v ren of
    Just t' -> t'
    Nothing -> t
  TRigid _ -> t
  TCon _ -> t
  TApp f a -> TApp (replaceVars ren f) (replaceVars ren a)
  TFun a b -> TFun (replaceVars ren a) (replaceVars ren b)
  TTuple as -> TTuple (map (replaceVars ren) as)
  TList a -> TList (replaceVars ren a)

generalise :: [Int] -> Type -> TI Scheme
generalise open t = do
  sub <- getSubst
  -- A local helper can receive its element type from a later call site.
  -- Do not disconnect an unresolved Storable requirement from that use.
  required <- inspect (\(S _ _ ks _ _ ev) -> pendingMethods sub ks ev)
  let blocked = required ++ concatMap (freeVarsType . applySubst sub . TVar) open
      t' = applySubst sub t
      qs = filter (\v -> not (v `elem` blocked)) (freeVarsType t')
  pure (Scheme qs t')

pendingMethods :: Subst -> [(String,Int)] -> Evidence -> [Int]
pendingMethods sub ks ev = concatMap pending (requirements ev)
  where
    pending (NeedType t) = freeVarsType (applySubst sub t)
    pending (NeedConstructor t) = constructorVars (applySubst sub t) []
    -- Instance selection for Parsec s u only depends on Parsec. Its s
    -- and u are ordinary parameters and must remain polymorphic. For a
    -- transformer, retain the underlying constructor that supplies evidence.
    constructorVars (TApp f a) args = constructorVars f (a:args)
    constructorVars (TCon name) args = concat [constructorVars a [] | (i,a) <- zip [0..] args,hasUnary ks name i]
    constructorVars t _ = freeVarsType t

skolemise :: Scheme -> TI Type
skolemise (Scheme qs t) = do
  ids <- mapM (const freshId) qs
  let rigid q i = if enumId q then enumBase+i else if eqId q then eqBase+i else if realFloatId q then realFloatBase+i else if fractionalId q then fractionalBase+i else if numericId q then 1000000000+i else i
  pure (replaceVars [(q,TRigid (rigid q i)) | (q,i) <- zip qs ids] t)

-- Type syntax --------------------------------------------------------------

typeVars :: HsType -> [String]
typeVars t = uniqueNames (collectAll t)
  where
    collectAll x = case x of
      HTStrict _ a -> collectAll a
      HTVar _ n -> [n]
      HTCon _ _ -> []
      HTApp _ f a -> collectAll f ++ collectAll a
      HTFun _ a b -> collectAll a ++ collectAll b
      HTTuple _ as -> concatMap collectAll as
      HTList _ a -> collectAll a

uniqueNames :: [String] -> [String]
uniqueNames = distinctNames

readSignature :: HsType -> TI Scheme
readSignature ty = do
  let ns = typeVars ty
  checkKinds ty
  ids <- mapM (const freshId) ns
  t <- convertType [] (zip ns (map TVar ids)) ty
  pure (Scheme ids t)

readOpenType :: HsType -> TI Type
readOpenType ty = do
  let ns = typeVars ty
  checkKinds ty
  vs <- mapM (const freshVar) ns
  convertType [] (zip ns vs) ty

convertType :: [String] -> [(String, Type)] -> HsType -> TI Type
convertType expanding env ty = case ty of
  HTStrict _ a -> convertType expanding env a
  HTVar sp n -> case lookup n env of
    Just t -> pure t
    Nothing -> failAt sp ("unbound type variable '" ++ n ++ "'")
  HTCon sp n -> convertCon sp expanding env n []
  HTApp _ _ _ ->
    let (headTy, args) = typeSpine ty []
    in case headTy of
      HTCon sp n -> convertCon sp expanding env n args
      HTVar sp n -> case (lookup n env,args) of
        (Just f,[a]) -> fmap (TApp f) (convertType expanding env a)
        (Nothing,_) -> failAt sp ("unbound type variable '" ++ n ++ "'")
        _ -> failAt sp "expected unary type variable"
      _ -> abort "invalid type application"
  HTFun _ a b -> do
    a' <- convertType expanding env a
    b' <- convertType expanding env b
    pure (TFun a' b')
  HTTuple _ as -> do
    as' <- mapM (convertType expanding env) as
    pure (TTuple as')
  HTList _ a -> do
    a' <- convertType expanding env a
    pure (TList a')

typeSpine :: HsType -> [HsType] -> (HsType, [HsType])
typeSpine (HTApp _ f a) args = typeSpine f (a : args)
typeSpine t args = (t, args)

-- A parameter used as an application head has kind Type -> Type. Keep
-- this information for later uses such as StateT Maybe Int, where Maybe
-- must be supplied unsaturated. Other arguments still require kind Type.
unaryKey :: String -> Int -> String
unaryKey name i = "\0unary:" ++ name ++ ":" ++ show i

kindUses :: [(String,Int)] -> Bool -> HsType -> [(String,Bool,Span)]
kindUses ks want ty = case ty of
  HTVar sp v -> [(v,want,sp)]
  HTStrict _ a -> kindUses ks want a
  HTList _ a -> plain a
  HTTuple _ xs -> concatMap plain xs
  HTFun _ a b -> plain a ++ plain b
  HTApp _ _ _ -> case typeSpine ty [] of
    (HTVar sp v,args) -> (v,True,sp) : concatMap plain args
    (HTCon _ n,args) -> concat [kindUses ks (hasUnary ks n i) a | (i,a) <- zip [0..] args]
    _ -> []
  _ -> []
  where plain = kindUses ks False

hasUnary :: [(String,Int)] -> String -> Int -> Bool
hasUnary ks n i = case lookup (unaryKey n i) ks of
  Just _ -> True
  Nothing -> False

checkKinds :: HsType -> TI ()
checkKinds ty = do
  ks <- getKinds
  let uses = kindUses ks False ty
      higher = [v | (v,True,_) <- uses]
  case [(v,sp) | (v,False,sp) <- uses,v `elem` higher] of
    (v,sp):_ -> failAt sp ("inconsistent kind for type variable '" ++ v ++ "'")
    [] -> pure ()

convertArgumentType :: [String] -> [(String,Type)] -> [(String,Int)] -> String -> (Int,HsType) -> TI Type
convertArgumentType expanding env ks name (i,arg) =
  if not (hasUnary ks name i) then convertType expanding env arg else case typeSpine arg [] of
    (HTVar _ _,[]) -> convertType expanding env arg
    (HTCon sp n,args) -> do
      aliases <- getAliases
      case lookup n ks of
        Just arity | length args + 1 == arity -> case lookup n aliases of
          Nothing -> do
            ts <- mapM (convertArgumentType expanding env ks n) (zip [0..] args)
            pure (foldl TApp (TCon n) ts)
          Just _ -> do
            -- Eta-reduced synonyms such as Reader r must expose the
            -- underlying constructor to method selection.
            v <- freshVar
            full <- convertCon sp expanding (("\0eta",v):env) n (args ++ [HTVar sp "\0eta"])
            case full of
              TApp f x | x == v && not (v `elem` map TVar (freeVarsType f)) -> pure f
              _ -> failAt sp ("cannot partially apply synonym '" ++ n ++ "'")
        _ -> failAt sp ("expected unary type constructor, found '" ++ n ++ "'")
    _ -> abort ("expected unary type argument of " ++ name)

convertCon :: Span -> [String] -> [(String, Type)] -> String -> [HsType] -> TI Type
convertCon sp expanding env n args = do
  aliases <- getAliases
  case lookup n aliases of
    Just (Alias params body) -> expandAlias sp expanding env n args params body
    Nothing -> do
      kinds <- getKinds
      case lookup n kinds of
        Nothing -> failAt sp ("unknown type constructor '" ++ n ++ "'")
        Just arity ->
          if length args /= arity
          then failAt sp ("type constructor '" ++ n ++ "' expects " ++
                          show arity ++ " argument(s), but got " ++ show (length args))
          else do
            args' <- mapM (convertArgumentType expanding env kinds n) (zip [0..] args)
            pure (foldl TApp (TCon n) args')

expandAlias :: Span -> [String] -> [(String, Type)] -> String -> [HsType]
            -> [String] -> HsType -> TI Type
expandAlias sp expanding env n args params body
  | length args /= length params = failAt sp
      ("type synonym '" ++ n ++ "' expects " ++ show (length params) ++
       " argument(s), but got " ++ show (length args))
  | n `elem` expanding = failAt sp ("cyclic type synonym '" ++ n ++ "'")
  | otherwise = do
      args' <- mapM (convertType expanding env) args
      convertType (n : expanding) (zip params args') body

-- Builtins -----------------------------------------------------------------

mono :: Type -> Scheme
mono = Scheme []

forall1 :: (Type -> Type) -> Scheme
forall1 f = Scheme [0] (f (TVar 0))

forall2 :: (Type -> Type -> Type) -> Scheme
forall2 f = Scheme [0, 1] (f (TVar 0) (TVar 1))

forall3 :: (Type -> Type -> Type -> Type) -> Scheme
forall3 f = Scheme [0, 1, 2] (f (TVar 0) (TVar 1) (TVar 2))

fun2 :: Type -> Type -> Type -> Type
fun2 a b c = TFun a (TFun b c)

fun3 :: Type -> Type -> Type -> Type -> Type
fun3 a b c d = TFun a (TFun b (TFun c d))

builtinEnv :: TypeEnv
builtinEnv =
  [ ("True", mono tBool), ("False", mono tBool), ("otherwise", mono tBool)
  , ("[]", forall1 TList)
  , (":", forall1 (\a -> fun2 a (TList a) (TList a)))
  , ("+", mono (fun2 tInt tInt tInt))
  , ("-", mono (fun2 tInt tInt tInt))
  , ("*", mono (fun2 tInt tInt tInt))
  , ("div", mono (fun2 tInt tInt tInt))
  , ("mod", mono (fun2 tInt tInt tInt))
  , ("quot", mono (fun2 tInt tInt tInt))
  , ("rem", mono (fun2 tInt tInt tInt))
  , ("/", mono (fun2 tDouble tDouble tDouble))
  , ("**", mono (fun2 tDouble tDouble tDouble))
  , ("^", mono (fun2 tInt tInt tInt))
  , ("==", forall1 (\a -> fun2 a a tBool))
  , ("/=", forall1 (\a -> fun2 a a tBool))
  , ("<", forall1 (\a -> fun2 a a tBool))
  , ("<=", forall1 (\a -> fun2 a a tBool))
  , (">", forall1 (\a -> fun2 a a tBool))
  , (">=", forall1 (\a -> fun2 a a tBool))
  , ("min", forall1 (\a -> fun2 a a a))
  , ("max", forall1 (\a -> fun2 a a a))
  , ("compare", forall1 (\a -> fun2 a a (TCon "#Uhs.Base.Ordering")))
  , ("&&", mono (fun2 tBool tBool tBool))
  , ("||", mono (fun2 tBool tBool tBool))
  , ("not", mono (TFun tBool tBool))
  , ("negate", Scheme [1000000000] (TFun (TVar 1000000000) (TVar 1000000000)))
  , ("id", forall1 (\a -> TFun a a))
  , ("const", forall2 (\a b -> fun2 a b a))
  , ("flip", forall3 (\a b c -> TFun (fun2 a b c) (fun2 b a c)))
  , (".", Scheme [0, 1, 2]
      (TFun (TFun (TVar 1) (TVar 2))
       (TFun (TFun (TVar 0) (TVar 1)) (TFun (TVar 0) (TVar 2)))))
  , ("$", forall2 (\a b -> TFun (TFun a b) (TFun a b)))
  , ("seq", forall2 (\a b -> fun2 a b b))
  , ("++", forall1 (\a -> fun2 (TList a) (TList a) (TList a)))
  , ("mempty",forall1 id), ("mappend",forall1 (\a -> fun2 a a a))
  , ("<>",forall1 (\a -> fun2 a a a)), ("mconcat",forall1 (\a -> TFun (TList a) a))
  , ("!!", forall1 (\a -> fun2 (TList a) tInt a))
  , ("head", forall1 (\a -> TFun (TList a) a))
  , ("tail", forall1 (\a -> TFun (TList a) (TList a)))
  , ("null", forall1 (\a -> TFun (TList a) tBool))
  , ("length", forall1 (\a -> TFun (TList a) tInt))
  , ("reverse", forall1 (\a -> TFun (TList a) (TList a)))
  , ("concat", forall1 (\a -> TFun (TList (TList a)) (TList a)))
  , ("map", forall2 (\a b -> fun2 (TFun a b) (TList a) (TList b)))
  , ("filter", forall1 (\a -> fun2 (TFun a tBool) (TList a) (TList a)))
  , ("concatMap", forall2 (\a b -> fun2 (TFun a (TList b)) (TList a) (TList b)))
  , ("foldr", Scheme [0, 1]
      (fun3 (TFun (TVar 0) (TFun (TVar 1) (TVar 1))) (TVar 1)
       (TList (TVar 0)) (TVar 1)))
  , ("and", mono (TFun (TList tBool) tBool))
  , ("or", mono (TFun (TList tBool) tBool))
  , ("fst", forall2 (\a b -> TFun (TTuple [a, b]) a))
  , ("snd", forall2 (\a b -> TFun (TTuple [a, b]) b))
  , ("show", forall1 (\a -> TFun a tString))
  , ("shows", forall1 (\a -> fun2 a tString tString))
  , ("showList",forall1 (\a -> fun2 (TList a) tString tString))
  , ("showsPrec", forall1 (\a -> fun3 tInt a tString tString))
  , ("error", forall1 (\a -> TFun tString a))
  , ("undefined", forall1 id)
  , ("ord", mono (TFun tChar tInt))
  , ("chr", mono (TFun tInt tChar))
  , ("fromEnum", Scheme [enumBase] (TFun (TVar enumBase) tInt))
  , ("toEnum", Scheme [enumBase] (TFun tInt (TVar enumBase)))
  , ("print", forall1 (\a -> TFun a (tIO tUnit)))
  , ("putStr", mono (TFun tString (tIO tUnit)))
  , ("putStrLn", mono (TFun tString (tIO tUnit)))
  , ("putChar", mono (TFun tChar (tIO tUnit)))
  , ("getLine", mono (tIO tString))
  , ("getChar", mono (tIO tChar))
  , ("readIO", mono (TFun tString (tIO tInt)))
  , ("sqrt", mono (TFun tDouble tDouble))
  , ("pi", mono tDouble)
  , ("fromIntegral", mono (TFun tInt tDouble))
  , ("toInteger",mono (TFun tInt (TCon "Integer")))
  , ("fromInteger",mono (TFun (TCon "Integer") tInt))
  , ("fromRational",Scheme [fractionalBase] (TFun tRatio (TVar fractionalBase)))
  , ("encodeFloat",Scheme [realFloatBase] (fun2 (TCon "Integer") tInt (TVar realFloatBase)))
  , ("abs", Scheme [1000000000] (TFun (TVar 1000000000) (TVar 1000000000)))
  , ("minBound",forall1 id), ("maxBound",forall1 id)
  , ("round", mono (TFun tDouble tInt))
  , ("hostArgs", mono (tIO (TList tString)))
  , ("hostExit", mono (tIO tUnit))
  , ("hostEnv", mono (TFun tString (tIO tString)))
  , ("hostRead", mono (TFun tString (tIO tString)))
  , ("hostExists", mono (TFun tString (tIO tBool)))
  , ("hostWrite", mono (fun2 tString tString (tIO tUnit)))
  , ("hostError", mono (TFun tString (tIO tUnit)))
  , ("hostCommand", mono (TFun tString (tIO tBool)))
  , ("return", forall2 (\m a -> TFun a (TApp m a)))
  , ("pure", forall2 (\m a -> TFun a (TApp m a)))
  , ("fail", forall2 (\m a -> TFun tString (TApp m a)))
  , ("userError", mono (TFun tString (TCon "IOError")))
  , ("ioError", forall1 (\a -> TFun (TCon "IOError") (tIO a)))
  , ("catch", forall1 (\a -> fun2 (tIO a) (TFun (TCon "IOError") (tIO a)) (tIO a)))
  , (">>=", forall3 (\m a b -> fun2 (TApp m a) (TFun a (TApp m b)) (TApp m b)))
  , (">>", forall3 (\m a b -> fun2 (TApp m a) (TApp m b) (TApp m b)))
  , ("fmap", mapActionType), ("<$>",mapActionType), ("<*>",applyActionType)
  , ("mapM",forall3 (\m a b -> fun2 (TFun a (TApp m b)) (TList a) (TApp m (TList b))))
  ]

mapActionType :: Scheme
mapActionType = forall3 (\m a b -> fun2 (TFun a b) (TApp m a) (TApp m b))

applyActionType :: Scheme
applyActionType = forall3 (\m a b -> fun2 (TApp m (TFun a b)) (TApp m a) (TApp m b))

-- Declaration groups -------------------------------------------------------

foldableEnv :: TypeEnv
foldableEnv = [("null",forall2 (\m x -> TFun (TApp m x) tBool)),
               ("foldr",forall3 (\m a b -> fun3 (fun2 a b b) b (TApp m a) b)),
               ("length",forall2 (\m x -> TFun (TApp m x) tInt))]

overloadedEnv :: TypeEnv
overloadedEnv =
  let n = 1000000000
      a = TVar n
      arith op = (op,Scheme [n] (fun2 a a a))
      f = TVar fractionalBase
      frac ty = Scheme [fractionalBase] ty
      i = TVar integralBase
      integral op = (op,Scheme [integralBase] (fun2 i i i))
  in [("^",Scheme [n,integralBase] (fun2 a i a)), ("fromIntegral",Scheme [n] (TFun tInt a)),
      ("fromInteger",Scheme [n] (TFun (TCon "Integer") a)),
      ("/",frac (fun2 f f f)), ("round",Scheme [realFloatBase] (TFun (TVar realFloatBase) tInt))] ++ map arith ["+","-","*"] ++
      map integral ["div","quot","rem","mod"]

-- Private primitive names survive re-export through ordinary modules, but
-- source names only enter scope through their respective import lists.
ioPrimitives :: TypeEnv
ioPrimitives =
  let h = TCon "Handle"
      process = TCon "ProcessHandle"
      text = TCon "Text"
      bytes = TCon "ByteString"
      err = TCon "IOError"
      some = TCon "SomeException"
      floatPred = Scheme [realFloatBase] (TFun (TVar realFloatBase) tBool)
      i = TVar integralBase
      zero = forall2 TApp
      liftTwo m a b c = fun3 (fun2 a b c) (TApp m a) (TApp m b) (TApp m c)
      choice = forall2 (\m a -> fun2 (TApp m a) (TApp m a) (TApp m a))
      optional = TApp (TCon "#Uhs.Base.Maybe")
      eitherTy e a = TApp (TApp (TCon "#Uhs.Base.Either") e) a
      buf = TApp (TCon "Ptr")
      unit = tIO tUnit
      open = mono (fun2 tString tInt (tIO h))
  in [ ("unsafePerformIO",forall1 (\a -> TFun (tIO a) a))
     , ("%",Scheme [integralBase] (fun2 i i (TApp (TCon "#Uhs.Ratio.Ratio") i)))
     , ("bigLiteral",mono (TFun tString (TCon "Integer")))
     , ("hostSystem",mono (TFun tInt tString)), ("xor",mono (fun2 tInt tInt tInt))
     , ("toList",forall2 (\t a -> TFun (TApp t a) (TList a)))
     , ("myThreadId",mono (tIO (TCon "ThreadId")))
     , ("ask",forall2 TApp), ("get",forall2 TApp)
     , ("reader",forall3 (\m r a -> TFun (TFun r a) (TApp m a)))
     , ("asks",forall3 (\m r a -> TFun (TFun r a) (TApp m a)))
     , ("local",forall3 (\m r a -> fun2 (TFun r r) (TApp m a) (TApp m a)))
     , ("gets",forall3 (\m s a -> TFun (TFun s a) (TApp m a)))
     , ("put",forall2 (\m s -> TFun s (TApp m tUnit)))
     , ("modify",forall2 (\m s -> TFun (TFun s s) (TApp m tUnit)))
     , ("modify'",forall2 (\m s -> TFun (TFun s s) (TApp m tUnit)))
     , ("state",forall3 (\m s a -> TFun (TFun s (TTuple [a,s])) (TApp m a)))
     , ("tell",forall2 (\m w -> TFun w (TApp m tUnit)))
     , ("listen",forall3 (\m w a -> TFun (TApp m a) (TApp m (TTuple [a,w]))))
     , ("censor",forall3 (\m w a -> fun2 (TFun w w) (TApp m a) (TApp m a)))
     , ("writer",forall3 (\m w a -> TFun (TTuple [a,w]) (TApp m a)))
     , ("readMVar",forall1 (\a -> TFun (TApp (TCon "MVar") a) (tIO a)))
     , ("tryPutMVar",forall1 (\a -> fun2 (TApp (TCon "MVar") a) a (tIO tBool)))
     , ("atomicSwapIORef",forall1 (\a -> fun2 (TApp (TCon "IORef") a) a (tIO a)))
     , ("atomicModifyStrict",forall2 (\a b -> fun2 (TApp (TCon "IORef") a) (TFun a (TTuple [a,b])) (tIO b)))
     , ("exitCodePrim",forall1 (\a -> TFun tInt (tIO a)))
     , ("systemPrim",mono (TFun tString (tIO tInt)))
     , ("spawnPrim",mono (fun3 (TList tString) (TList (TList tString)) tInt (tIO process)))
     , ("waitChildPrim",mono (TFun process (tIO tInt)))
     , ("childPipePrim",mono (fun2 process tInt (tIO h)))
     , ("environmentPrim",mono (TFun tUnit (tIO (TList tString))))
     , ("executablePrim",mono (TFun tUnit (tIO tString)))
     , ("nowNS",mono (TFun tUnit (tIO tInt)))
     , ("doesFileExist",mono (TFun tString (tIO tBool)))
     , ("doesDirectoryExist",mono (TFun tString (tIO tBool)))
     , ("getFileSize",mono (TFun tString (tIO tInt)))
     , ("mtimeNS",mono (TFun tString (tIO tInt)))
     , ("setMtimeNS",mono (fun2 tString tInt unit))
     , ("makeDirPrim",mono (fun2 tString tInt unit))
     , ("setCurrentDirectory",mono (TFun tString unit))
     , ("removeFile",mono (TFun tString unit)), ("removeDirectory",mono (TFun tString unit))
     , ("canonicalizePath",mono (TFun tString (tIO tString)))
     , ("getDirectoryContents",mono (TFun tString (tIO (TList tString))))
     , ("copyFileWithMetadata",mono (fun2 tString tString unit))
     , ("ap",applyActionType),("empty",zero),("mzero",zero),("<|>",choice),("mplus",choice)
     , ("liftA2",Scheme [0,1,2,3] (liftTwo (TVar 0) (TVar 1) (TVar 2) (TVar 3)))
     , ("lift",forall3 (\t m a -> TFun (TApp m a) (TApp (TApp t m) a)))
     , ("forM",forall3 (\m a b -> fun2 (TList a) (TFun a (TApp m b)) (TApp m (TList b))))
     , ("typeOf",forall1 (\a -> TFun a (TCon "#Data.Typeable.TypeRep")))
     , ("cast",forall2 (\a b -> TFun a (optional b)))
     , ("toException",forall1 (\e -> TFun e some))
     , ("fromException",forall1 (\e -> TFun some (optional e)))
     , ("displayException",forall1 (\e -> TFun e tString))
     , ("throwIO",forall2 (\e a -> TFun e (tIO a)))
     , ("throw",forall2 TFun), ("evaluate",forall1 (\a -> TFun a (tIO a)))
     , ("catch",forall2 (\e a -> fun2 (tIO a) (TFun e (tIO a)) (tIO a)))
     , ("try",forall2 (\e a -> TFun (tIO a) (tIO (eitherTy e a))))
     , ("Handler",forall2 (\e a -> TFun (TFun e (tIO a)) (TApp (TCon "#Control.Exception.Handler") a)))
     , ("callStack",mono (TCon "CallStack"))
     , ("prettyCallStack",mono (TFun (TCon "CallStack") tString))
     , ("traceStack",forall1 (\a -> fun2 tString a a))
     , ("toLower",mono (TFun tChar tChar)), ("toUpper",mono (TFun tChar tChar))
     , ("isSpace",mono (TFun tChar tBool)), ("isDigit",mono (TFun tChar tBool))
     , ("isAlpha",mono (TFun tChar tBool)), ("isAlphaNum",mono (TFun tChar tBool))
     , ("isUpper",mono (TFun tChar tBool)), ("intToDigit",mono (TFun tInt tChar))
     , ("isLower",mono (TFun tChar tBool)), ("isHexDigit",mono (TFun tChar tBool)), ("digitToInt",mono (TFun tChar tInt))
     , ("double2Float",mono (TFun tDouble (TCon "Float"))), ("float2Double",mono (TFun (TCon "Float") tDouble))
     , ("binaryMantissa",mono (TFun tDouble (TCon "Integer"))), ("binaryExponent",mono (TFun tDouble tInt))
     , ("widenReal",Scheme [realFloatBase] (TFun (TVar realFloatBase) tDouble))
     , ("readDoublePrim",mono (TFun tString tDouble)), ("readFloatPrim",mono (TFun tString (TCon "Float")))
     , ("isNaN",floatPred), ("isInfinite",floatPred), ("isNegativeZero",floatPred)
     , ("textPack",mono (TFun tString text)), ("textUnpack",mono (TFun text tString))
     , ("textLength",mono (TFun text tInt)), ("textEmpty",mono text)
     , ("textAppend",mono (fun2 text text text)), ("textConcat",mono (TFun (TList text) text))
     , ("encodeUtf8",mono (TFun text bytes))
     , ("decodeUtf8",mono (TFun bytes text))
     , ("bytesTake",mono (fun2 tInt bytes bytes)), ("bytesDrop",mono (fun2 tInt bytes bytes))
     , ("bytesIndex",mono (fun2 bytes tInt tInt))
     , ("bytesReadFile",mono (TFun tString (tIO bytes)))
     , ("bytesPack",mono (TFun (TList tInt) bytes)), ("bytesUnpack",mono (TFun bytes (TList tInt)))
     , ("bytesLength",mono (TFun bytes tInt)), ("bytesEmpty",mono bytes)
     , ("bytesAppend",mono (fun2 bytes bytes bytes)), ("bytesConcat",mono (TFun (TList bytes) bytes))
     , ("hPutBytes",mono (fun2 h bytes unit))
     , ("peekCString",mono (TFun (TCon "CString") (tIO tString)))
     , ("newCString",mono (TFun tString (tIO (TCon "CString"))))
     , ("registerStringCallback",mono (TFun (TFun tString unit) (tIO tInt)))
     , ("releaseStringCallback",mono (TFun tInt unit))
     , ("ioeGetErrorString",mono (TFun err tString))
     , ("isUserError",mono (TFun err tBool)), ("isEOFError",mono (TFun err tBool))
     , ("isDoesNotExistError",mono (TFun err tBool)), ("isPermissionError",mono (TFun err tBool))
     , ("stdin",mono h), ("stdout",mono h), ("stderr",mono h)
     , ("openTextPrim",open), ("openBinaryPrim",open)
     , ("hClose",mono (TFun h unit)), ("hFlush",mono (TFun h unit))
     , ("hIsClosed",mono (TFun h (tIO tBool))), ("hIsEOF",mono (TFun h (tIO tBool)))
     , ("hIsOpen",mono (TFun h (tIO tBool)))
     , ("hGetChar",mono (TFun h (tIO tChar))), ("hGetLine",mono (TFun h (tIO tString)))
     , ("hGetContents",mono (TFun h (tIO tString)))
     , ("hGetContentsStrict",mono (TFun h (tIO tString)))
     , ("hPutStr",mono (fun2 h tString unit)), ("hPutStrLn",mono (fun2 h tString unit))
     , ("hPutBuf",forall1 (\a -> fun3 h (buf a) tInt unit))
     , ("hGetBuf",forall1 (\a -> fun3 h (buf a) tInt (tIO tInt))) ]

-- Instances are selected after unification, not from the spelling of a
-- pointer expression. In particular plusPtr has independent input/output types.
foreignEnv :: TypeEnv
foreignEnv =
  let ptr = TApp (TCon "Ptr")
      cell = TApp (TCon "MVar")
      chan = TApp (TCon "Chan")
      ref = TApp (TCon "IORef")
      unit = tIO tUnit
  in [ ("mallocBytes",forall1 (\a -> TFun tInt (tIO (ptr a))))
     , ("mallocArray0",mono (TFun tInt (tIO (ptr tInt))))
     , ("plusPtr",forall2 (\a b -> fun2 (ptr a) tInt (ptr b)))
     , ("castPtr",forall2 (\a b -> TFun (ptr a) (ptr b)))
     , ("peek",forall1 (\a -> TFun (ptr a) (tIO a)))
     , ("poke",forall1 (\a -> fun2 (ptr a) a unit))
     , ("peekElemOff",forall1 (\a -> fun2 (ptr a) tInt (tIO a)))
     , ("pokeElemOff",forall1 (\a -> fun3 (ptr a) tInt a unit))
     , ("sizeOf",forall1 (\a -> TFun a tInt)), ("alignment",forall1 (\a -> TFun a tInt))
     , ("shiftL",mono (fun2 tInt tInt tInt))
     , ("printf",mono (fun2 tString tDouble unit))
     , ("trace",forall1 (\a -> fun2 tString a a))
     , ("newIORef",forall1 (\a -> TFun a (tIO (ref a))))
     , ("readIORef",forall1 (\a -> TFun (ref a) (tIO a)))
     , ("writeIORef",forall1 (\a -> fun2 (ref a) a unit))
     , ("modifyIORef",forall1 (\a -> fun2 (ref a) (TFun a a) unit))
     , ("modifyIORef'",forall1 (\a -> fun2 (ref a) (TFun a a) unit))
     , ("newChan",forall1 (\a -> tIO (chan a)))
     , ("readChan",forall1 (\a -> TFun (chan a) (tIO a)))
     , ("writeChan",forall1 (\a -> fun2 (chan a) a unit))
      , ("newEmptyMVar",forall1 (\a -> tIO (cell a)))
      , ("newMVar",forall1 (\a -> TFun a (tIO (cell a))))
     , ("takeMVar",forall1 (\a -> TFun (cell a) (tIO a)))
     , ("putMVar",forall1 (\a -> fun2 (cell a) a unit))
     , ("forkIO",mono (TFun unit (tIO (TCon "ThreadId")))) ]

-- Returns (bindings introduced here, complete environment).  Strongly
-- connected value bindings are inferred in dependency order.  Each recursive
-- component is monomorphic while checked and generalised together afterwards.
-- Explicit signatures use skolems for the definition check, but remain
-- polymorphic at recursive uses.
inferUnit :: TypeEnv -> [HsDecl] -> Maybe String -> TI (TypeEnv, TypeEnv)
inferUnit env ds entry = do
  result <- inferBindings True env ds
  checkEffects
  -- The entry point can be the only context fixing the constructor of
  -- `pure ()`. Do this before selecting instances, not after codegen.
  case entry of
    Nothing -> pure ()
    Just n -> case lookup n (fst result) of
      Just (Scheme _ (TApp (TVar m) _)) -> unifyAt noSpan (TVar m) (TCon "IO")
      _ -> pure ()
  pure result

inferGroup :: TypeEnv -> [HsDecl] -> TI (TypeEnv, TypeEnv)
inferGroup = inferBindings False

inferBindings :: Bool -> TypeEnv -> [HsDecl] -> TI (TypeEnv, TypeEnv)
inferBindings _ env [] = pure ([], env)
inferBindings top env ds = do
  cons <- prepareTypes ds
  sigs <- collectSignatures ds
  let defs = makeValueDefs ds
      -- Source units share a whole-program type environment. Closed
      -- imported functions absent from the dependency graph cannot affect
      -- generalisation. Preserve open schemes, primitives and constructors
      -- (including constructors used only in patterns).
      referenced = indexNames [(n,()) | ValueDef _ _ _ deps <- defs,n <- deps]
      keep (n@('\0':_),scheme) = case findName n referenced of
        Just _ -> True
        Nothing -> not (null (freeVarsScheme scheme))
      keep _ = True
      base = cons ++ (if top && not (null (drop 500 env)) then filter keep env else env)
      components = orderedComponents (valueGraph defs)
      table = indexIds [(i, d) | d@(ValueDef i _ _ _) <- defs]
  vals <- inferComponents top base (freeVarsEnv base) sigs table components
  pure (cons ++ vals, vals ++ cons ++ env)

data ValueDef = ValueDef Int [String] [HsDecl] [String]

-- A local overload needs its own argument just as a top-level function
-- does. Renaming is deterministic, so we can use the local's unique ID
-- between inference passes, even with several shadowing definitions.
recordLocal :: String -> String -> TI ()
recordLocal name tag = updateEvidence (\ev -> ev { localContexts = ("\0local:" ++ name,tag):localContexts ev })

-- Cache free IDs, not substituted types: later equations can still fix an
-- open type, but a closed imported scheme never needs scanning again.
inferComponents :: Bool -> TypeEnv -> [Int] -> TypeEnv -> Index ValueDef -> [[Int]] -> TI TypeEnv
inferComponents _ _ _ _ _ [] = pure []
inferComponents top base open sigs table (component : rest) = do
  let selected = map (\i -> atId (error "missing component") i table) component
      decls = concatMap (\(ValueDef _ _ ds _) -> ds) selected
      binders = collectValueBinders decls
  pre <- predeclare binders sigs
  let active = pre ++ base
  -- An SCC's fresh variables cannot occur in earlier, closed definitions.
  -- Open variables are already retained by the environment. Limit scans
  -- during generalisation to this SCC, then restore use order for rewriting.
  prior <- inspect evidenceOf
  if top then updateEvidence (\ev -> (emptyEvidence (overloadNumbers ev)) { localInts = localInts ev }) else pure ()
  mapM_ (inferBinding active) decls
  resolved <- finaliseBinders open sigs pre
  let functions = [n | HsFunBind _ (HsMatch _ n (_:_) _:_) <- decls,not (n `elem` map fst sigs)]
  req <- inspect actionRequirements
  sub <- getSubst
  let captured = concatMap (freeVarsType . applySubst sub . TVar) open
      release binding@(n,scheme@(Scheme qs t)) | n `elem` functions = do
        let vars = [v | v <- freeVarsType t,not (v `elem` qs),v `elem` map fst req,top || not (v `elem` captured)]
            candidate = Scheme (vars ++ qs) t
            family = inferredAction req candidate
            selected = case family of { Just _ -> candidate; Nothing -> scheme }
        -- A Num-only helper may acquire another requirement after its
        -- callee is qualified on a later pass (for example, reads + (-1)).
        let key = if isQualifiedFunction n then dropWhile (/= '\0') (drop 3 n) else n
        if top || (isQualifiedFunction n && take 8 n /= "\0q:@num:") then pure () else
          case (family,numericFamily selected) of
            (Just tag,Just numbers) -> recordLocal key ("@ctx:" ++ tag ++ "|" ++ numbers)
            (Just tag,Nothing) -> recordLocal key tag
            (Nothing,Just numbers) | not (isQualifiedFunction n) -> recordLocal key numbers
            _ -> pure ()
        pure (n,selected)
      release binding = pure binding
  vals <- mapM release resolved
  if top then updateEvidence (\ev -> ev { methodUses = methodUses ev ++ methodUses prior,
    localContexts = localContexts ev ++ localContexts prior, requirements = [] }) else
    -- Only closed machine signatures can authorize a local scalar entry.
    -- Keep them out of the inference environment of subsequent modules.
    case [b | b@(_,s) <- vals,intFunctionArity s > 0] of
      [] -> pure ()
      workers -> updateEvidence (\ev -> ev { localInts = workers ++ localInts ev })
  later <- inferComponents top (vals ++ base) (freeVarsEnv vals ++ open) sigs table rest
  pure (vals ++ later)

makeValueDefs :: [HsDecl] -> [ValueDef]
makeValueDefs ds = number 1 (mergeDecls (concatMap raw ds))
  where
    raw d = case d of
      HsFunBind sp ms -> map (\m@(HsMatch _ n _ _) -> ([n], HsFunBind sp [m])) ms
      HsPatBind _ p _ -> (map fst (patBinders p), d) : []
      _ -> []
    number _ [] = []
    number i ((ns, decls) : rest) =
      ValueDef i (uniqueNames ns) decls (uniqueNames (concatMap declDependencies decls)) :
      number (i + 1) rest

mergeDecls :: [([String], HsDecl)] -> [([String], [HsDecl])]
mergeDecls ds = [(fst (head group),map snd group) | group <- groupNames key ds]
  where
    key ([n],_) = Just n
    key _ = Nothing

valueGraph :: [ValueDef] -> [(Int, [Int])]
valueGraph defs = map edges defs
  where
    edges (ValueDef i _ _ deps) = (i, uniqueInts (concatMap depIds deps))
    owners = indexNames [(n,i) | ValueDef i ns _ _ <- defs, n <- ns]
    depIds n = maybeList (findName n owners)

uniqueInts :: [Int] -> [Int]
uniqueInts [] = []
uniqueInts (x : xs) = x : uniqueInts (filter (/= x) xs)

orderedComponents :: [(Int, [Int])] -> [[Int]]
-- Kosaraju: finish dependents in the transpose first, then walk the
-- dependency graph in decreasing finish time. Each edge is visited twice.
orderedComponents graph = groups Vacant finished
  where
    forward = indexIds graph
    backward = foldr addEdge Vacant [(j,i) | (i,ds) <- graph, j <- ds]
    addEdge (j,i) tree = putId j (i : atId [] j tree) tree
    finished = snd (walk backward (reverse (map fst graph)) Vacant [])
    groups _ [] = []
    groups seen (i:is) = case walk forward [i] seen [] of
      (_, []) -> groups seen is
      (visited, members) -> members : groups visited is
    walk _ [] seen acc = (seen, acc)
    walk edges (i:is) seen acc
      | atId False i seen = walk edges is seen acc
      | otherwise = case walk edges (atId [] i edges) (putId i True seen) acc of
          (visited, done) -> walk edges is visited (i : done)

declDependencies :: HsDecl -> [String]
declDependencies d = case d of
  HsFunBind _ ms -> concatMap (\(HsMatch _ _ _ rhs) -> rhsDependencies rhs) ms
  HsPatBind _ _ rhs -> rhsDependencies rhs
  _ -> []

rhsDependencies :: HsRhs -> [String]
rhsDependencies rhs = case rhs of
  HsTrialRhs _ e ws -> exprDependencies e ++ concatMap declDependencies ws
  HsUnRhs e ws -> exprDependencies e ++ concatMap declDependencies ws
  HsGuardRhs _ gs ws -> concatMap (\(_, g, e) -> exprDependencies g ++ exprDependencies e) gs ++
                        concatMap declDependencies ws

exprDependencies :: HsExpr -> [String]
exprDependencies e = case e of
  HsVar _ q -> [leafName q]
  HsCon _ q -> [leafName q]
  HsApp _ f a -> exprDependencies f ++ exprDependencies a
  HsInfixApp _ a q b -> leafName q : (exprDependencies a ++ exprDependencies b)
  HsOpChain _ a ops -> exprDependencies a ++ concatMap opDeps ops
  HsNegApp _ a -> exprDependencies a
  HsLambda _ _ body -> exprDependencies body
  HsLet _ ds body -> concatMap declDependencies ds ++ exprDependencies body
  HsIf _ c a b -> exprDependencies c ++ exprDependencies a ++ exprDependencies b
  HsCase _ a alts -> exprDependencies a ++ concatMap altDeps alts
  HsDo _ ss -> concatMap stmtDependencies ss
  HsTuple _ es -> concatMap exprDependencies es
  HsList _ es -> concatMap exprDependencies es
  HsEnum _ a b c -> maybeDeps a ++ maybeDeps b ++ maybeDeps c
  HsListComp _ a ss -> exprDependencies a ++ concatMap stmtDependencies ss
  HsSectionL _ a q -> leafName q : exprDependencies a
  HsSectionR _ q a -> leafName q : exprDependencies a
  HsExprType _ a _ -> exprDependencies a
  _ -> []
  where
    opDeps (_, q, a) = leafName q : exprDependencies a
    maybeDeps Nothing = []
    maybeDeps (Just a) = exprDependencies a
    altDeps (HsAlt _ _ rhs ws) = rhsDependencies rhs ++ concatMap declDependencies ws

stmtDependencies :: HsStmt -> [String]
stmtDependencies st = case st of
  HsGenStmt _ _ e -> exprDependencies e
  HsLetStmt _ ds -> concatMap declDependencies ds
  HsExprStmt _ e -> exprDependencies e

collectValueBinders :: [HsDecl] -> [(String, Span)]
collectValueBinders ds = uniqueBinders (concatMap binder ds)
  where
    binder d = case d of
      HsFunBind _ ms -> concatMap funBinder ms
      HsPatBind _ p _ -> patBinders p
      _ -> []
    funBinder (HsMatch sp n _ _) = [(n, sp)]

uniqueBinders :: [(String, Span)] -> [(String, Span)]
uniqueBinders [] = []
uniqueBinders ((n, sp) : rest) =
  (n, sp) : uniqueBinders (filter (\(m, _) -> m /= n) rest)

collectSignatures :: [HsDecl] -> TI TypeEnv
collectSignatures ds = do
  ss <- mapM readOne ds
  pure (concat ss)
  where
    readOne d = case d of
      HsTypeSig sp ns ctx ty -> do
        let nums = case ctx of
              Just (HsContext cs) -> [c | c@(HTApp _ (HTCon _ "Num") _) <- cs]
              _ -> []
        s <- if not (all isQualifiedFunction ns) then constrainedSignature sp ctx ty
             else if null nums then readSignature ty else constrainedSignature sp (Just (HsContext nums)) ty
        pure (map (\n -> (n, s)) ns)
      _ -> pure []

constrainedSignature :: Span -> Maybe HsContext -> HsType -> TI Scheme
constrainedSignature _ Nothing ty = readSignature ty
constrainedSignature _ (Just (HsContext [HTCon _ "HasCallStack"])) ty = readSignature ty
constrainedSignature sp (Just (HsContext cs)) ty = do
  let names = typeVars ty
      constraint (HTApp _ (HTCon _ cls) (HTVar _ n))
        | n `elem` names && cls `elem` ["Enum","Integral","Num","Ord","Eq","RealFloat"] = pure (cls,n)
      constraint _ = failAt sp "these type-class contexts are not supported"
  required <- mapM constraint cs
  fresh <- mapM (const freshId) names
  let var n i = if required == [("Num",n)] then TVar (1000000000+i)
        else if ("Integral",n) `elem` required || ("Num",n) `elem` required then tInt
        else if ("RealFloat",n) `elem` required then TVar (realFloatBase+i)
        else if ("Enum",n) `elem` required then TVar (enumBase+i)
        else if ("Eq",n) `elem` required || ("Ord",n) `elem` required then TVar (eqBase+i) else TVar i
      bindings = [(n,var n i) | (n,i) <- zip names fresh]
  t <- convertType [] bindings ty
  pure (Scheme [i | (_,TVar i) <- bindings] t)

predeclare :: [(String, Span)] -> TypeEnv -> TI TypeEnv
predeclare [] _ = pure []
predeclare ((n, _) : rest) sigs = do
  s <- case lookup n sigs of
    Just s -> pure s
    Nothing -> fmap mono freshVar
  ss <- predeclare rest sigs
  pure ((n, s) : ss)

finaliseBinders :: [Int] -> TypeEnv -> TypeEnv -> TI TypeEnv
finaliseBinders _ _ [] = pure []
finaliseBinders base sigs ((n, s) : rest) = do
  s' <- case lookup n sigs of
    Just declared -> do
      sub <- getSubst
      pure (applyScheme sub declared)
    Nothing -> case s of
      Scheme [] t -> generalise base t
      _ -> pure s
  ss <- finaliseBinders base sigs rest
  pure ((n, s') : ss)

definitionType :: TypeEnv -> String -> TI Type
definitionType env n = case lookup n env of
  Nothing -> abort ("internal error: no predeclared type for '" ++ n ++ "'")
  Just s -> skolemise s

lookupValue :: Span -> TypeEnv -> QName -> TI Type
lookupValue sp env [n] | take 2 n == "\0?" = failAt sp ("ambiguous import '" ++ drop 2 n ++ "'\nhelp: qualify the reference with the module name or an import alias")
lookupValue sp env [n] | take 2 n == "\0!" = failAt sp ("unbound name '" ++ drop 2 n ++ "'")
lookupValue sp env q = case lookup (joinDot q) env of
  Just s -> do
    ty <- instantiate s
    case q of
      [name] | needsEvidence name -> remember sp name ty
      ["fromIntegral"] -> case ty of
        TFun _ (TVar v) -> remember sp "fromIntegral" (TVar v)
        _ -> pure ()
      [name] | name `elem` ["peek","poke","peekElemOff","pokeElemOff","sizeOf","alignment"] -> remember sp name ty
      [name] | name `elem` ["+","-","*","/","^","div","mod","quot","rem"] -> case ty of
        TFun (TVar v) _ | numericId v -> remember sp name (TVar v)
        _ -> pure ()
      _ -> pure ()
    pure ty
  Nothing -> do
    names <- inspect (\(S _ _ _ _ table _) -> table)
    failAt sp ("unbound name '" ++ joinDot q ++ "'" ++ nameHint names env (joinDot q))

-- Recover user spellings only on failure. Top-level bindings are visible
-- even if their SCC has not been checked yet. Local IDs must be in scope.
nameHint :: RenTable -> TypeEnv -> String -> String
nameHint names env missing
  | length missing < 3 = ""
  | otherwise = case filter (nearName missing) candidates of
      n:_ -> "\nhelp: did you mean `" ++ n ++ "`?"
      [] -> ""
  where
    inScope = indexNames env
    visible (_,NameInfo _ _ _ TopName) = True
    visible (n,_) = case findName n inScope of
      Just _ -> True
      Nothing -> False
    candidates = [n | (_,NameInfo _ n _ _) <- filter visible names] ++
                 [n | (n,_) <- env, take 1 n /= "\0"]

-- One insertion, deletion, substitution or transposition. Do not offer a
-- guess based on a merely shared prefix.
nearName :: String -> String -> Bool
nearName [] [_] = True
nearName [_] [] = True
nearName (a:as) (b:bs)
  | a == b = nearName as bs
  | otherwise = as == bs || as == b:bs || a:as == bs || case (as,bs) of
      (x:xs,y:ys) -> a == y && b == x && xs == ys
      _ -> False
nearName _ _ = False

inferBinding :: TypeEnv -> HsDecl -> TI ()
inferBinding env d = case d of
  HsFunBind _ ms -> mapM_ (inferMatch env) ms
  HsPatBind sp p rhs -> do
    t <- inferRhs env rhs
    bs <- inferPat env t p
    mapM_ (checkPatternBinder env sp) bs
  _ -> pure ()

checkPatternBinder :: TypeEnv -> Span -> (String, Type) -> TI ()
checkPatternBinder env sp (n, actual) = do
  expected <- definitionType env n
  unifyAt sp expected actual

inferMatch :: TypeEnv -> HsMatch -> TI ()
inferMatch env (HsMatch sp n ps rhs) = do
  expected <- definitionType env n
  if isQualifiedFunction n then remember sp ("\0ev:context" ++ n) expected else pure ()
  args <- mapM (const freshVar) ps
  bindings <- inferPatList env args ps
  result <- inferRhs (map monoBinding bindings ++ env) rhs
  unifyAt sp expected (foldr TFun result args)

monoBinding :: (String, Type) -> (String, Scheme)
monoBinding (n, t) = (n, mono t)

inferRhs :: TypeEnv -> HsRhs -> TI Type
inferRhs env rhs = case rhs of
  HsTrialRhs sp e ws -> do
    (_, env') <- inferGroup env ws
    ty <- inferExpr env' e
    item <- freshVar
    unifyAt sp ty (TList item)
    currentType item
  HsUnRhs e ws -> do
    (_, env') <- inferGroup env ws
    inferExpr env' e
  HsGuardRhs sp gs ws -> do
    (_, env') <- inferGroup env ws
    result <- freshVar
    mapM_ (inferGuard env' result) gs
    currentType result
  where
    inferGuard env' result (sp, g, e) = do
      tg <- inferExpr env' g
      unifyAt sp tg tBool
      te <- inferExpr env' e
      unifyAt sp result te

-- Patterns -----------------------------------------------------------------

inferPatList :: TypeEnv -> [Type] -> [HsPat] -> TI [(String, Type)]
inferPatList _ [] [] = pure []
inferPatList env (t : ts) (p : ps) = do
  bs <- inferPat env t p
  bss <- inferPatList env ts ps
  pure (bs ++ bss)
inferPatList _ _ _ = abort "internal error: pattern/type arity mismatch"

-- Integer values in signed machine range use the same canonical payload as
-- Int. A literal pattern can match either; the other equations or a signature
-- decide which arithmetic to use for the rest of the function.
integralPattern :: Span -> Type -> TI [(String,Type)]
integralPattern sp expected = do
  n <- freshId
  unifyAt sp expected (TVar (integralBase+n))
  pure []

inferPat :: TypeEnv -> Type -> HsPat -> TI [(String, Type)]
inferPat env expected p = case p of
  PVar sp n | isGiven n -> do
    remember sp n expected
    pure [(n,expected)]
  PVar _ n -> pure [(n, expected)]
  PWild _ -> pure []
  PIntLit sp _ -> integralPattern sp expected
  PNegInt sp _ -> integralPattern sp expected
  PCharLit sp _ -> unifyAt sp expected tChar >> pure []
  PStrLit sp _ -> unifyAt sp expected tString >> pure []
  PTuple sp ps -> do
    ts <- mapM (const freshVar) ps
    unifyAt sp expected (TTuple ts)
    inferPatList env ts ps
  PList sp ps -> do
    a <- freshVar
    unifyAt sp expected (TList a)
    bss <- mapM (inferPat env a) ps
    pure (concat bss)
  PAs _ n q -> do
    bs <- inferPat env expected q
    pure ((n, expected) : bs)
  PTilde _ q -> inferPat env expected q
  PBang _ q -> inferPat env expected q
  PCon sp q ps -> inferConstructorPat env sp expected q ps
  PInfix sp l q r -> inferConstructorPat env sp expected q [l, r]
  PInfixChain sp _ _ -> failAt sp
    "unresolved pattern operator chain; run resolveFixities before inferModule"

inferConstructorPat :: TypeEnv -> Span -> Type -> QName -> [HsPat] -> TI [(String, Type)]
inferConstructorPat env sp expected q ps = do
  con <- lookupValue sp env q
  args <- mapM (const freshVar) ps
  result <- freshVar
  unifyAt sp con (foldr TFun result args)
  unifyAt sp expected result
  inferPatList env args ps

-- Data types and synonyms --------------------------------------------------

prepareTypes :: [HsDecl] -> TI TypeEnv
prepareTypes ds = do
  let alias (HsTypeDecl _ _ _ _) = True
      alias _ = False
  mapM_ registerType (filter (not . alias) ds)
  ks <- getKinds
  let synonyms = map (completeAlias ks) (filter alias ds)
  mapM_ registerType synonyms
  mapM_ validateAlias synonyms
  css <- mapM constructorDecl ds
  pure (concat css)

-- A synonym may itself denote a constructor (type PairOf a = Pair a).
-- Eta-expand it using the kind of the data declaration, including ones
-- later in the same group. A use in a value signature still has to saturate.
completeAlias :: [(String,Int)] -> HsDecl -> HsDecl
completeAlias ks decl@(HsTypeDecl sp n params rhs) = case typeSpine rhs [] of
  (HTCon _ headName,args) -> case lookup headName ks of
    Just arity | arity > length args ->
      let extra = ["\0alias" ++ show i | i <- [length args+1..arity]]
      in HsTypeDecl sp n (params ++ extra) (foldl (HTApp sp) rhs (map (HTVar sp) extra))
    _ -> decl
  _ -> decl
completeAlias _ decl = decl

registerType :: HsDecl -> TI ()
registerType d = case d of
  HsInstDecl _ _ (HTApp _ (HTCon _ "Enum") (HTCon _ n)) _ -> do
    ks <- getKinds
    putKinds ((enumKey n,0):ks)
  HsTypeDecl _ n params _ -> addType n params Nothing
  HsDataDecl sp _ n params cs deriv -> do
    addType n params Nothing
    if any derivesEnum deriv then do
      if null params && all nullary cs then do
        ks <- getKinds
        putKinds ((enumKey n,0):ks)
      else failAt sp "deriving Enum requires a nullary enumeration"
    else pure ()
  HsNewtypeDecl _ _ n params _ deriv -> do
    addType n params Nothing
    as <- getAliases
    let roles = [(effectKey cls n,Alias [] param) | HTApp _ (HTCon _ cls) param <- deriv,
                 cls `elem` ["MonadReader","MonadState","MonadWriter"]]
    putAliases (roles ++ as)
  _ -> pure ()
  where
    derivesEnum (HTCon _ "Enum") = True
    derivesEnum _ = False
    nullary (HsConDecl _ _ []) = True
    nullary _ = False
    addType n params _ = do
      ks <- getKinds
      let fields (HsConDecl _ _ ts) = ts
          fields (HsRecConDecl _ _ fs) = map snd fs
          types = case d of
            HsDataDecl _ _ _ _ cs _ -> concatMap fields cs
            HsNewtypeDecl _ _ _ _ c _ -> fields c
            HsTypeDecl _ _ _ body -> [body]
            _ -> []
          uses = concatMap (kindUses ks False) types
          higher = [v | (v,True,_) <- uses]
          roles = [(unaryKey n i,1) | (i,v) <- zip [0..] params, v `elem` higher]
      case [(v,sp) | (v,False,sp) <- uses,v `elem` higher] of
        (v,sp):_ -> failAt sp ("inconsistent kind for type parameter '" ++ v ++ "'")
        [] -> putKinds ((n,length params):roles ++ ks)
      case d of
        HsTypeDecl _ _ ps body -> do
          as <- getAliases
          putAliases ((n, Alias ps body) : as)
        _ -> pure ()

validateAlias :: HsDecl -> TI ()
validateAlias (HsTypeDecl _ _ params body) = do
  vs <- mapM (const freshVar) params
  _ <- convertType [] (zip params vs) body
  pure ()
validateAlias _ = pure ()

constructorDecl :: HsDecl -> TI TypeEnv
constructorDecl d = case d of
  HsClassDecl _ _ _ _ signatures -> collectSignatures signatures
  HsForeignImport _ _ _ n ty -> do
    scheme <- readSignature ty
    pure [(n,scheme)]
  HsForeignExport sp _ _ _ -> failAt sp "foreign export is not supported"
  HsDataDecl sp ctx n params cs _ -> do
    checkDataContext sp ctx
    css <- mapM (constructorScheme n params) cs
    pure (concat css)
  HsNewtypeDecl sp ctx n params c _ -> do
    checkDataContext sp ctx
    constructorScheme n params c
  _ -> pure []

checkDataContext :: Span -> Maybe HsContext -> TI ()
checkDataContext _ Nothing = pure ()
checkDataContext _ (Just (HsContext [])) = pure ()
checkDataContext sp _ = failAt sp "data type contexts are not supported"

constructorScheme :: String -> [String] -> HsConDecl -> TI TypeEnv
constructorScheme typeName params con = do
  ids <- mapM (const freshId) params
  let vars = map TVar ids
      result = foldl TApp (TCon typeName) vars
  case con of
    HsConDecl _ n tys -> do
      args <- mapM (convertType [] (zip params vars)) tys
      pure [(n, Scheme ids (foldr TFun result args))]
    HsRecConDecl _ n fields -> do
      args <- mapM (convertType [] (zip params vars) . snd) fields
      let conScheme = (n, Scheme ids (foldr TFun result args))
          selectors = map (\(fn, ft) -> (fn, Scheme ids (TFun result ft)))
                        (zip (map fst fields) args)
      pure (conScheme : selectors)

-- Expressions --------------------------------------------------------------

inferExpr :: TypeEnv -> HsExpr -> TI Type
inferExpr env e = case e of
  HsVar sp q -> lookupValue sp env q
  HsCon sp q -> lookupValue sp env q
  HsIntLit sp i -> do
    t <- numericLiteral sp
    if i < 0 then remember sp "magnitude" t else pure ()
    pure t
  HsCharLit _ _ -> pure tChar
  HsStrLit _ _ -> pure tString
  HsFloatLit sp _ -> fractionLiteral sp
  HsApp sp f a -> do
    tf <- inferExpr env f
    ta <- inferExpr env a
    r <- freshVar
    unifyAt sp tf (TFun ta r)
    currentType r
  HsInfixApp sp a q b -> do
    op <- lookupValue sp env q
    ta <- inferExpr env a
    tb <- inferExpr env b
    r <- freshVar
    unifyAt sp op (fun2 ta tb r)
    currentType r
  HsOpChain sp _ _ -> failAt sp
    "unresolved expression operator chain; run resolveFixities before inferModule"
  HsNegApp sp a -> do
    t <- inferExpr env a
    n <- numericVar
    unifyAt sp t n
    remember sp "negate" (TFun n n)
    currentType t
  HsLambda _ ps body -> do
    args <- mapM (const freshVar) ps
    bs <- inferPatList env args ps
    result <- inferExpr (map monoBinding bs ++ env) body
    pure (foldr TFun result args)
  HsLet _ ds body -> do
    (_, env') <- inferGroup env ds
    inferExpr env' body
  HsIf _ c a b -> do
    tc <- inferExpr env c
    withHint "the condition after `if` must be Bool; use a comparison such as `x /= 0` for an Int"
      (unifyAt (exprSpan c) tc tBool)
    ta <- inferExpr env a
    tb <- inferExpr env b
    withHint "both branches of an `if` must have the same type" (unifyAt (exprSpan b) ta tb)
    currentType ta
  HsCase sp scrut alts -> do
    ts <- inferExpr env scrut
    result <- freshVar
    mapM_ (inferAlt env ts result) alts
    currentType result
  HsDo sp stmts -> inferDo sp env stmts
  HsTuple _ es -> do
    ts <- mapM (inferExpr env) es
    pure (TTuple ts)
  HsList _ es -> do
    a <- freshVar
    mapM_ (inferListItem env a) es
    fmap TList (currentType a)
  HsEnum sp a b c -> do
    item <- freshVar
    mapM_ (inferListItem env item) (maybeList a ++ maybeList b ++ maybeList c)
    t <- currentType item
    overloaded <- inspect (overloadNumbers . evidenceOf)
    case t of
      TCon "Char" -> pure tString
      TCon "Integer" -> remember sp "\0integerRange" t >> pure (TList t)
      -- A surrounding signature can still choose Integer. Keep this
      -- variable connected to the range until specialization in this unit.
      TVar _ | overloaded -> do
        i <- freshId
        let value = TVar (integralBase+i)
        unifyAt sp item value
        remember sp "\0integerRange" value
        fmap TList (currentType value)
      _ -> do
        unifyAt sp item tInt
        pure (TList tInt)
  HsListComp _ body quals -> do
    env' <- inferQualifiers env quals
    t <- inferExpr env' body
    pure (TList t)
  HsSectionL sp a q -> do
    op <- lookupValue sp env q
    ta <- inferExpr env a
    b <- freshVar
    r <- freshVar
    unifyAt sp op (fun2 ta b r)
    pure (TFun b r)
  HsSectionR sp q b -> do
    op <- lookupValue sp env q
    tb <- inferExpr env b
    a <- freshVar
    r <- freshVar
    unifyAt sp op (fun2 a tb r)
    pure (TFun a r)
  HsExprType sp a ty -> do
    actual <- inferExpr env a
    expected <- readOpenType ty
    unifyAt sp expected actual
    currentType expected

withHint :: String -> TI a -> TI a
withHint hint (Pass check) = Pass (\state -> case check state of
  Left err -> Left (err ++ "\nhelp: " ++ hint)
  Right result -> Right result)

inferListItem :: TypeEnv -> Type -> HsExpr -> TI ()
inferListItem env expected e = do
  t <- inferExpr env e
  unifyAt (exprSpan e) expected t

maybeList :: Maybe a -> [a]
maybeList Nothing = []
maybeList (Just x) = [x]

inferAlt :: TypeEnv -> Type -> Type -> HsAlt -> TI ()
inferAlt env scrut result (HsAlt sp p rhs ws) = do
  bs <- inferPat env scrut p
  let patEnv = map monoBinding bs ++ env
  (_, env') <- inferGroup patEnv ws
  t <- inferRhs env' rhs
  unifyAt sp result t

inferQualifiers :: TypeEnv -> [HsStmt] -> TI TypeEnv
inferQualifiers env [] = pure env
inferQualifiers env (st : rest) = case st of
  HsGenStmt sp p e -> do
    te <- inferExpr env e
    a <- freshVar
    unifyAt sp te (TList a)
    bs <- inferPat env a p
    inferQualifiers (map monoBinding bs ++ env) rest
  HsLetStmt _ ds -> do
    (_, env') <- inferGroup env ds
    inferQualifiers env' rest
  HsExprStmt sp e -> do
    te <- inferExpr env e
    unifyAt sp te tBool
    inferQualifiers env rest

inferDo :: Span -> TypeEnv -> [HsStmt] -> TI Type
inferDo sp _ [] = failAt sp "empty do block"
inferDo sp env [HsExprStmt _ e] = do
  t <- inferExpr env e
  a <- freshVar
  unifyAt sp t (tIO a)
  currentType t
inferDo sp env (st : rest) = case st of
  HsExprStmt esp e -> do
    t <- inferExpr env e
    a <- freshVar
    unifyAt esp t (tIO a)
    inferDo sp env rest
  HsGenStmt gsp p e -> do
    te <- inferExpr env e
    a <- freshVar
    unifyAt gsp te (tIO a)
    bs <- inferPat env a p
    inferDo sp (map monoBinding bs ++ env) rest
  HsLetStmt _ ds -> do
    (_, env') <- inferGroup env ds
    inferDo sp env' rest
inferDo sp _ [_] = failAt sp "do block must end in an expression"
