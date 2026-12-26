module Uhs.Base where
import qualified Uhs.PrimIO as BasicIO
import qualified Data.Char as BasicChar
import qualified Data.Foldable as Fold

readFile :: FilePath -> IO String
readFile path = BasicIO.openTextPrim path 0 >>= BasicIO.hGetContents
getContents = BasicIO.hGetContents BasicIO.stdin
interact f = getContents >>= (putStr . f)

data Maybe a = Nothing | Just a
data Either a b = Left a | Right b
data Ordering = LT | EQ | GT deriving (Eq,Ord,Enum,Show)

maybe d _ Nothing = d
maybe _ f (Just x) = f x
either f g (Left x) = f x
either f g (Right y) = g y

instance Show a => Show (Maybe a) where
  showsPrec _ Nothing s = "Nothing" ++ s
  showsPrec p (Just x) s = let t = "Just " ++ showsPrec 11 x "" in
    if p > 10 then "(" ++ t ++ ")" ++ s else t ++ s
instance Functor Maybe where { fmap f Nothing = Nothing; fmap f (Just a) = Just (f a) }
instance Applicative Maybe where { pure = Just; Nothing <*> x = Nothing; Just f <*> x = fmap f x }
instance Monad Maybe where { Nothing >>= k = Nothing; Just x >>= k = k x }
instance MonadFail Maybe where { fail s = Nothing }
instance Alternative Maybe where { empty = Nothing; Nothing <|> y = y; x <|> y = x }
instance MonadPlus Maybe
instance Functor (Either e) where { fmap f (Left e) = Left e; fmap f (Right x) = Right (f x) }
instance Applicative (Either e) where { pure = Right; Left e <*> x = Left e; Right f <*> x = fmap f x }
instance Monad (Either e) where { Left e >>= k = Left e; Right x >>= k = k x }

showString :: String -> ShowS
showString s rest = s ++ rest
showChar :: Char -> ShowS
showChar c rest = c : rest
renderListInternal f xs = '[':render xs
  where
    render [] = "]"
    render [x] = f x ++ "]"
    render (x:xs) = f x ++ (',':render xs)

f $! x = seq x (f x)
infixr 1 =<<
(=<<) :: Monad m => (a -> m b) -> m a -> m b
f =<< m = m >>= f
sequence_ :: Monad m => [m a] -> m ()
sequence_ actions = foldr (>>) (return ()) actions
mapM_ :: (Monad m,Foldable t) => (a -> m b) -> t a -> m ()
mapM_ f xs = foldr (\x rest -> f x >> rest) (return ()) xs
sequence :: Monad m => [m a] -> m [a]
sequence actions = mapM id actions
traverse :: Applicative f => (a -> f b) -> [a] -> f [b]
traverse f xs = foldr (\x rest -> (:) <$> f x <*> rest) (pure []) xs
sequenceA :: Applicative f => [f a] -> f [a]
sequenceA xs = traverse id xs
foldMap :: Monoid m => (a -> m) -> [a] -> m
foldMap f xs = foldr (\x acc -> f x <> acc) mempty xs

maximumBy cmp [] = error "maximumBy: empty structure"
maximumBy cmp (x:xs) = foldl (\a b -> case cmp a b of { GT -> a; _ -> b }) x xs
minimumBy cmp [] = error "minimumBy: empty structure"
minimumBy cmp (x:xs) = foldl (\a b -> case cmp a b of { GT -> b; _ -> a }) x xs
maximum xs = maximumBy compare xs
minimum xs = minimumBy compare xs
product, sum :: (Foldable t, Num a) => t a -> a
product xs = foldr (*) 1 xs
sum xs = foldr (+) 0 xs
quotRem a b = (quot a b,rem a b)
divMod a b = (div a b,mod a b)

any, all :: Foldable t => (a -> Bool) -> t a -> Bool
any p = foldr (\x rest -> p x || rest) False
all p = foldr (\x rest -> p x && rest) True
foldl f z [] = z
foldl f z (x:xs) = foldl f (f z x) xs
foldl' :: Foldable t => (b -> a -> b) -> b -> t a -> b
foldl' f z xs = go z (Fold.toList xs)
  where
    go b [] = b
    go b (a:as) = b `seq` (let next = f b a in seq next (go next as))
foldl1' f [] = error "foldl1': empty list"
foldl1' f (x:xs) = foldl' f x xs
foldl1 f [] = error "foldl1: empty list"
foldl1 f (x:xs) = foldl f x xs
foldr1 f [] = error "foldr1: empty list"
foldr1 f [x] = x
foldr1 f (x:xs) = f x (foldr1 f xs)

elem, notElem :: Eq a => a -> [a] -> Bool
elem x [] = False
elem x (y:ys) = x == y || elem x ys
notElem x xs = not (elem x xs)
lookup :: Eq a => a -> [(a,b)] -> Maybe b
lookup k [] = Nothing
lookup k ((x,y):xs) = if k == x then Just y else lookup k xs
find f [] = Nothing
find f (x:xs) = if f x then Just x else find f xs
last [] = error "last: empty list"
last [x] = x
last (_:xs) = last xs
init [] = error "init: empty list"
init [x] = []
init (x:xs) = x:init xs
cycle [] = error "cycle: empty list"
cycle xs = let ys = xs ++ ys in ys
iterate f x = x : iterate f (f x)
repeat x = let xs = x:xs in xs
replicate :: Int -> a -> [a]
replicate n x = take n (repeat x)
until p f x = if p x then x else until p f (f x)

take, drop :: Int -> [a] -> [a]
take n xs | n <= 0 = []
take n [] = []
take n (x:xs) = x : take (n-1) xs
drop n xs | n <= 0 = xs
drop n [] = []
drop n (_:xs) = drop (n-1) xs
splitAt n xs = (take n xs,drop n xs)
genericSplitAt = splitAt
takeWhile p [] = []
takeWhile p (x:xs) = if p x then x : takeWhile p xs else []
dropWhile p [] = []
dropWhile p (x:xs) = if p x then dropWhile p xs else x:xs
span p [] = ([],[])
span p rest@(x:xs) = if p x then let (a,b) = span p xs in (x:a,b) else ([],rest)
break p = span (not . p)

zipWith f [] ys = []
zipWith f xs [] = []
zipWith f (x:xs) (y:ys) = f x y : zipWith f xs ys
zip xs ys = zipWith (,) xs ys
zipWith3 _ [] _ _ = []
zipWith3 _ _ [] _ = []
zipWith3 _ _ _ [] = []
zipWith3 f (a:as) (b:bs) (c:cs) = f a b c : zipWith3 f as bs cs
zip3 = zipWith3 (,,)
unzip xs = (map fst xs,map snd xs)
unzip3 xs = (map (\(a,b,c) -> a) xs,map (\(a,b,c) -> b) xs,map (\(a,b,c) -> c) xs)
unzip4 xs = (map (\(a,b,c,d) -> a) xs,map (\(a,b,c,d) -> b) xs,map (\(a,b,c,d) -> c) xs,map (\(a,b,c,d) -> d) xs)
uncurry f (x,y) = f x y
curry f x y = f (x,y)
partition p xs = (filter p xs,filter (not . p) xs)
uncons [] = Nothing
uncons (x:xs) = Just (x,xs)
transpose [] = []
transpose ([]:xss) = transpose xss
transpose ((x:xs):xss) = (x:[y | (y:_) <- xss]) : transpose (xs:[ys | (_:ys) <- xss])

-- Emit each prefix's permutations without inspecting the remaining suffix.
permutations :: [a] -> [[a]]
permutations xs = xs : more [] xs
  where
    more seen [] = []
    more seen (y:ys) = foldr (places id) (more (y:seen) ys) (permutations seen)
      where
        places prefix [] rest = rest
        places prefix zs@(z:tail) rest = prefix (y : (zs ++ ys)) : places (prefix . (z:)) tail rest

intersect xs ys = filter (\x -> elem x ys) xs
nub :: Eq a => [a] -> [a]
nub = nubBy (==)
nubBy _ [] = []
nubBy eq (x:xs) = x : nubBy eq (filter (not . eq x) xs)
delete :: Eq a => a -> [a] -> [a]
delete = deleteBy (==)
deleteBy _ _ [] = []
deleteBy eq x (y:ys) = if eq x y then ys else y:deleteBy eq x ys
groupBy _ [] = []
groupBy eq (x:xs) = let (ys,zs) = span (eq x) xs in (x:ys) : groupBy eq zs
group xs = groupBy (==) xs
mapAccumL _ s [] = (s,[])
mapAccumL f s (x:xs) = let { (t,y) = f s x; (u,ys) = mapAccumL f t xs } in (u,y:ys)
findIndex p xs = go 0 xs where { go i [] = Nothing; go i (x:xs) = if p x then Just i else go (i+1) xs }
elemIndex x = findIndex (==x)

sort :: Ord a => [a] -> [a]
sort xs = sortBy compare xs
sortOn :: Ord b => (a -> b) -> [a] -> [a]
sortOn f xs = map snd (sortBy (\p q -> compare (fst p) (fst q)) (map key xs))
  where key x = let k = f x in seq k (k,x)
sortBy cmp xs = sort (length xs) xs
  where sort n ys | n < 2 = ys
                  | otherwise = let { k = div n 2; (a,b) = splitAt k ys } in merge (sort k a) (sort (n-k) b)
        merge [] ys = ys
        merge xs [] = xs
        merge xs@(x:xt) ys@(y:yt) = if cmp x y == GT then y:merge xs yt else x:merge xt ys

lines [] = []
lines xs = takeWhile (/='\n') xs : lines (drop 1 (dropWhile (/='\n') xs))
unlines xs = concatMap (\line -> line ++ "\n") xs
words s = case dropWhile BasicChar.isSpace s of
  [] -> []
  rest -> let (x,xs) = break BasicChar.isSpace rest in x:words xs
unwords = intercalate " "
isPrefixOf [] ys = True
isPrefixOf xs [] = False
isPrefixOf (x:xs) (y:ys) = x == y && isPrefixOf xs ys
isSuffixOf xs ys = isPrefixOf (reverse xs) (reverse ys)
tails xs = xs : case xs of { [] -> []; _:rest -> tails rest }
isInfixOf xs ys = any (isPrefixOf xs) (tails ys)
stripPrefix [] ys = Just ys
stripPrefix (x:xs) (y:ys) | x == y = stripPrefix xs ys
stripPrefix _ _ = Nothing
intersperse sep [] = []
intersperse sep [x] = [x]
intersperse sep (x:xs) = x : sep : intersperse sep xs
intercalate sep [] = []
intercalate sep (x:xs) = x ++ concatMap (sep ++) xs
