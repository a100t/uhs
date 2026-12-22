module Data.Map.Internal where
import qualified Uhs.Tree as T

data Map k v = Map !(T.Tree k v)

instance (Show k, Show v) => Show (Map k v) where
  showsPrec p m s = if p > 10 then "(" ++ body ++ ")" ++ s else body ++ s
    where body = "fromList " ++ show (toList m)

empty = Map T.Tip
singletonWith strict k v = Map (T.store strict k v T.Tip T.Tip)
size (Map t) = T.count t
null (Map t) = T.count t == 0

lookup :: Ord k => k -> Map k v -> Maybe v
lookup k (Map t) = T.find compare k t
member :: Ord k => k -> Map k v -> Bool
member k m = maybe False (const True) (lookup k m)
notMember :: Ord k => k -> Map k v -> Bool
notMember k m = not (member k m)
findWithDefault :: Ord k => v -> k -> Map k v -> v
findWithDefault v k m = maybe v id (lookup k m)
infixl 9 !
(!) :: Ord k => Map k v -> k -> v
m ! k = findWithDefault (error "Map.!: key not found") k m
adjustValue :: Ord k => Bool -> (v -> v) -> k -> Map k v -> Map k v
adjustValue strict f k (Map t) = Map (T.adjust strict compare f k t)
lookupIndex :: Ord k => k -> Map k v -> Maybe Int
lookupIndex k (Map t) = T.indexOf compare k 0 t
elemAt i (Map t) = T.at i t
popMaximum T.Tip = Nothing
popMaximum (T.Bin _ _ k v l T.Tip) = Just ((k,v),l)
popMaximum (T.Bin _ _ k v l r) = case popMaximum r of
  Just (kv,rest) -> Just (kv,T.balance k v l rest)
  Nothing -> Nothing
delete :: Ord k => k -> Map k v -> Map k v
delete k (Map t) = Map (T.remove compare k t)

put :: Ord k => Bool -> (v -> v -> v) -> k -> v -> Map k v -> Map k v
put strict f k v (Map t) = Map (T.putWith strict compare f k v t)
build :: Ord k => Bool -> (v -> v -> v) -> [(k,v)] -> Map k v
build strict f xs = Map (T.build (\t (k,v) -> T.putWith strict compare f k v t) T.Tip xs)

foldrWithKey f z (Map t) = T.foldRight f z t
foldr f z m = foldrWithKey (\k v rest -> f v rest) z m
foldlWithKey' f z (Map t) = T.foldLeft f z t
foldl' f z m = foldlWithKey' (\acc k v -> f acc v) z m
keys m = foldrWithKey (\k v xs -> k:xs) [] m
elems m = foldr (:) [] m
toList m = foldrWithKey (\k v xs -> (k,v):xs) [] m
toAscList = toList
assocs = toList
mapValues strict f (Map t) = Map (T.mapValues strict f t)
filterWithKey p (Map t) = Map (T.keep p t)
filter p m = filterWithKey (\k v -> p v) m

mergeWith :: Ord k => Bool -> (v -> v -> v) -> Map k v -> Map k v -> Map k v
mergeWith strict f (Map l) (Map r) = Map (T.foldLeft (\t k v -> T.putWith strict compare f k v t) r l)
union :: Ord k => Map k v -> Map k v -> Map k v
union = mergeWith False const
unions :: Ord k => [Map k v] -> Map k v
unions ms = Prelude.foldr union empty ms
difference :: Ord k => Map k v -> Map k w -> Map k v
difference a b = filterWithKey (\k _ -> notMember k b) a
infixl 9 \\
(\\) :: Ord k => Map k v -> Map k w -> Map k v
(\\) = difference
intersection :: Ord k => Map k v -> Map k w -> Map k v
intersection a b = filterWithKey (\k _ -> member k b) a
intersectWith :: Ord k => Bool -> (v -> w -> c) -> Map k v -> Map k w -> Map k c
intersectWith strict f a b = foldlWithKey' step empty a
  where step acc k x = case lookup k b of
          Nothing -> acc
          Just y -> put strict const k (f x y) acc
