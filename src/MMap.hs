module MMap where

import qualified Data.Map as M

newtype MMap k v = MMap (M.Map k v)
  deriving (Show, Eq, Ord)

insertM :: (Ord k, Semigroup v) => M.Map k v -> k -> v -> M.Map k v
insertM m k v = M.alter (\case
  Nothing -> Just v
  Just v' -> Just $ v' <> v) k m

instance (Ord k, Semigroup v) => Semigroup (MMap k v) where
  (MMap a) <> (MMap b) = MMap $ M.foldlWithKey' insertM a b
instance (Ord k, Semigroup v) => Monoid (MMap k v) where
  mempty = MMap M.empty

lookup k (MMap m) = M.lookup k m
keys (MMap m) = M.keys m
mapWithKey f (MMap m) = M.mapWithKey f m
foldlWithKey' f a (MMap m) = M.foldlWithKey' f a m
empty = MMap M.empty
singleton k v = MMap $ M.singleton k v
null (MMap m) = M.null m

add :: (Ord k, Semigroup v) => MMap k v -> k -> v -> MMap k v
add (MMap m) k v = MMap (insertM m k v)

fromList :: (Ord k, Semigroup v) => [(k,v)] -> MMap k v
fromList = MMap . foldl' (\m (k,v) -> insertM m k v) M.empty

toList (MMap m) = M.toList m
