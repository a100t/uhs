module Data.IntMap where
import qualified Data.Map as M

type IntMap v = M.Map Int v
empty :: IntMap v
empty = M.empty
singleton :: Int -> v -> IntMap v
singleton = M.singleton
null :: IntMap v -> Bool
null = M.null
size :: IntMap v -> Int
size = M.size
member :: Int -> IntMap v -> Bool
member = M.member
lookup :: Int -> IntMap v -> Maybe v
lookup = M.lookup
insert :: Int -> v -> IntMap v -> IntMap v
insert = M.insert
insertWith :: (v -> v -> v) -> Int -> v -> IntMap v -> IntMap v
insertWith = M.insertWith
delete :: Int -> IntMap v -> IntMap v
delete = M.delete
fromList :: [(Int,v)] -> IntMap v
fromList = M.fromList
toList :: IntMap v -> [(Int,v)]
toList = M.toList
keys :: IntMap v -> [Int]
keys = M.keys
elems :: IntMap v -> [v]
elems = M.elems
map :: (a -> b) -> IntMap a -> IntMap b
map = M.map
union :: IntMap v -> IntMap v -> IntMap v
union = M.union
intersectionWith :: (a -> b -> c) -> IntMap a -> IntMap b -> IntMap c
intersectionWith = M.intersectionWith
