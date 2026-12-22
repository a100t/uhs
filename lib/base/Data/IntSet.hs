module Data.IntSet
  ( IntSet, empty, singleton, fromList, toList, toAscList, elems, member, notMember
  , insert, delete, union, unions, intersection, difference, size, null, isSubsetOf, filter, foldr ) where
import qualified Data.Set as S

newtype IntSet = IntSet (S.Set Int)
empty = IntSet S.empty
singleton i = IntSet (S.singleton i)
fromList xs = IntSet (S.fromList xs)
toList (IntSet xs) = S.toList xs
toAscList = toList
elems = toList
size (IntSet xs) = S.size xs
null (IntSet xs) = S.null xs
member i (IntSet xs) = S.member i xs
notMember i xs = not (member i xs)
insert i (IntSet xs) = IntSet (S.insert i xs)
delete i (IntSet xs) = IntSet (S.delete i xs)
union (IntSet a) (IntSet b) = IntSet (S.union a b)
unions :: [IntSet] -> IntSet
unions = Prelude.foldr union empty
intersection (IntSet a) (IntSet b) = IntSet (S.intersection a b)
difference (IntSet a) (IntSet b) = IntSet (S.difference a b)
isSubsetOf (IntSet a) (IntSet b) = S.isSubsetOf a b
filter f (IntSet xs) = IntSet (S.filter f xs)
foldr f z (IntSet xs) = S.foldr f z xs
