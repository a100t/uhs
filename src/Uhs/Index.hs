-- Persistent index for non-negative IDs. Low bits first so monotonically
-- increasing fresh IDs give a balanced tree without rotations.
module Uhs.Index where

import Data.List (foldl')

data Index a = Vacant | Branch (Maybe a) (Index a) (Index a)

findId :: Int -> Index a -> Maybe a
findId _ Vacant = Nothing
findId k (Branch v l r)
  | k == 0 = v
  | oddId k = findId (k `quot` 2) r
  | otherwise = findId (k `quot` 2) l

oddId :: Int -> Bool
oddId k = k `rem` 2 /= 0

putId :: Int -> a -> Index a -> Index a
putId k x Vacant = putId k x (Branch Nothing Vacant Vacant)
putId k x (Branch v l r)
  | k == 0 = Branch (Just x) l r
  | oddId k = Branch v l (putId (k `quot` 2) x r)
  | otherwise = Branch v (putId (k `quot` 2) x l) r

atId :: a -> Int -> Index a -> a
atId def key tree = case findId key tree of
  Just x -> x
  Nothing -> def

indexIds :: [(Int, a)] -> Index a
indexIds = foldr (\(k, v) rest -> putId k v rest) Vacant

-- A hash chooses a bucket, never the binding: collisions and shadowing
-- preserve the first-match semantics of the association list.
type Names a = Index [(String, a)]

nameHash :: String -> Int
nameHash key = foldl' (\n code -> (n * 31 + code) `rem` 65521) 0 (map fromEnum key)

indexNames :: [(String, a)] -> Names a
indexNames = foldr insertName Vacant

insertName :: (String,a) -> Names a -> Names a
insertName pair@(key,_) tree =
  let k = nameHash key
  in putId k (pair : atId [] k tree) tree

findName :: String -> Names a -> Maybe a
findName key tree = lookup key (atId [] (nameHash key) tree)

-- Preserve first occurrence order, without repeatedly filtering long
-- dependency lists (in particular record updates with hundreds of fields).
distinctNames :: [String] -> [String]
distinctNames xs = if null (drop 12 xs) then small xs else go Vacant xs
  where
    small [] = []
    small (x:rest) = x : small (filter (/=x) rest)
    go _ [] = []
    go seen (x:rest) = case findName x seen of
      Just _ -> go seen rest
      Nothing -> x : go (insertName (x,()) seen) rest

-- Group equations once without scanning the entire declaration list for
-- every binder. Unkeyed declarations retain their own position and group.
groupNames :: (a -> Maybe String) -> [a] -> [[a]]
groupNames _ [] = []
groupNames _ [x] = [[x]]
groupNames key xs = collect xs Vacant []
  where
    collect [] groups order = map (members groups) (reverse order)
    collect (x:rest) groups order = case key x of
      Nothing -> collect rest groups (Left x:order)
      Just n -> case findName n groups of
        Nothing -> collect rest (insertName (n,[x]) groups) (Right n:order)
        Just old -> collect rest (insertName (n,x:old) groups) order
    members _ (Left x) = [x]
    members groups (Right n) = maybe [] reverse (findName n groups)
