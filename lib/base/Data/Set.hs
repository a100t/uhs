module Data.Set
  ( Set, empty, singleton, null, size, member, notMember, insert, delete
  , union, unions, difference, (\\), intersection, disjoint, isSubsetOf
  , filter, partition, map, fromList, toList, toAscList, toDescList, elems
  , foldr, foldl', findMin, findMax ) where
import qualified Uhs.Tree as T

data Set a = Set !(T.Tree a ())

empty = Set T.Tip
singleton k = Set (T.node k () T.Tip T.Tip)
size (Set t) = T.count t
null xs = size xs == 0

member :: Ord a => a -> Set a -> Bool
member x (Set t) = maybe False (const True) (T.find compare x t)
notMember :: Ord a => a -> Set a -> Bool
notMember x s = not (member x s)
insert :: Ord a => a -> Set a -> Set a
insert x (Set t) = Set (T.put compare const x () t)
delete :: Ord a => a -> Set a -> Set a
delete x (Set t) = Set (T.remove compare x t)

foldr f z (Set t) = T.foldRight (\k _ acc -> f k acc) z t
foldl' f z (Set t) = T.foldLeft (\acc k _ -> f acc k) z t
toAscList xs = foldr (:) [] xs
toList = toAscList
elems = toAscList
toDescList xs = foldl' (flip (:)) [] xs
fromList :: Ord a => [a] -> Set a
fromList xs = Set (T.build (\t k -> T.put compare const k () t) T.Tip xs)
map :: Ord b => (a -> b) -> Set a -> Set b
map f xs = fromList (Prelude.map f (toList xs))

union :: Ord a => Set a -> Set a -> Set a
union (Set a) (Set b) = Set (T.foldLeft (\t k _ -> T.put compare const k () t) b a)
unions :: Ord a => [Set a] -> Set a
unions xs = Prelude.foldr union empty xs
filter p (Set t) = Set (T.keep (\k _ -> p k) t)
partition p s = (filter p s,filter (not . p) s)
difference :: Ord a => Set a -> Set a -> Set a
difference a b = filter (\k -> notMember k b) a
infixl 9 \\
(\\) :: Ord a => Set a -> Set a -> Set a
(\\) = difference
intersection :: Ord a => Set a -> Set a -> Set a
intersection a b = filter (\k -> member k b) a
disjoint :: Ord a => Set a -> Set a -> Bool
disjoint a b = foldr (\k rest -> notMember k b && rest) True a
isSubsetOf :: Ord a => Set a -> Set a -> Bool
isSubsetOf a b = size a <= size b && foldr (\k rest -> member k b && rest) True a
findMin xs = head (toAscList xs)
findMax xs = head (toDescList xs)
