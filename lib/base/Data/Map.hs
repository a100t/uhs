module Data.Map
  ( Map, empty, singleton, size, null, lookup, member, notMember, findWithDefault
  , lookupIndex, elemAt, insert, insertWith, delete, adjust, (!), fromList, fromListWith
  , map, mapWithKey, filter, filterWithKey, keys, elems, assocs, toList, toAscList
  , foldr, foldl', foldrWithKey, foldlWithKey', union, unions, unionWith
  , difference, (\\), intersection, intersectionWith, fromSet, keysSet, unionsWith, update, maxViewWithKey ) where
import Prelude hiding (lookup,null,filter,foldr,map)
import Data.Map.Internal
import qualified Data.Set as S

singleton = singletonWith False
adjust :: Ord k => (v -> v) -> k -> Map k v -> Map k v
adjust = adjustValue False
insert :: Ord k => k -> v -> Map k v -> Map k v
insert = put False const
insertWith :: Ord k => (v -> v -> v) -> k -> v -> Map k v -> Map k v
insertWith = put False
fromList :: Ord k => [(k,v)] -> Map k v
fromList = build False const
fromListWith :: Ord k => (v -> v -> v) -> [(k,v)] -> Map k v
fromListWith = build False
map f = mapValues False (\k v -> f v)
mapWithKey = mapValues False
unionWith :: Ord k => (v -> v -> v) -> Map k v -> Map k v -> Map k v
unionWith = mergeWith False
intersectionWith :: Ord k => (v -> w -> c) -> Map k v -> Map k w -> Map k c
intersectionWith = intersectWith False
unionsWith :: Ord k => (a -> a -> a) -> [Map k a] -> Map k a
unionsWith f = foldl'List (unionWith f) empty
  where foldl'List _ z [] = z
        foldl'List g z (m:ms) = let next = g z m in seq next (foldl'List g next ms)
fromSet :: Ord k => (k -> v) -> S.Set k -> Map k v
fromSet f s = fromList [(k,f k) | k <- S.toList s]
keysSet :: Ord k => Map k v -> S.Set k
keysSet m = S.fromList (keys m)
update :: Ord k => (a -> Maybe a) -> k -> Map k a -> Map k a
update f k m = case lookup k m of
  Nothing -> m
  Just x -> case f x of
    Nothing -> delete k m
    Just y -> adjust (const y) k m
maxViewWithKey (Map t) = case popMaximum t of
  Nothing -> Nothing
  Just (kv,rest) -> Just (kv,Map rest)
