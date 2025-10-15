module MMap where

import qualified Data.Map as M

newtype Map k v = Map (M.Map k v)

insertM :: (Ord k, Semigroup v) => M.Map k v -> k -> v -> M.Map k v
insertM m k v = M.alter (\case
  Nothing -> mempty
  Just v' -> Just $ v' <> v) k m

instance (Ord k, Semigroup v) => Semigroup (Map k v) where
  (Map a) <> (Map b) = Map $ M.foldlWithKey' insertM a b
instance (Ord k, Semigroup v) => Monoid (Map k v) where
  mempty = Map M.empty

lookup k (Map m) = M.lookup k m
keys (Map m) = M.keys m
mapWithKey f (Map m) = M.mapWithKey f m
foldlWithKey' f a (Map m) = M.foldlWithKey' f a m

fromList :: Ord k => [(k,v)] -> Map k v
fromList = Map . M.fromList
