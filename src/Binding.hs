module Binding where

import Prelude hiding ( lookup )
import qualified Prelude as P
import Control.Monad ( foldM )

import Types

data Binding = Binding
  { mapping :: [(Var, Value)]
  , dependencies :: [Timestamp] }
  deriving (Show, Eq, Ord)

empty :: Binding
empty = Binding [] []

ofList xs = Binding xs []

extend :: Binding -> Var -> Value -> Binding
extend (Binding subst d) v l = Binding ((v,l) : subst) d

lookup :: Var -> Binding -> Maybe Value
lookup k (Binding bs _) = P.lookup k bs

addDependency :: Binding -> Timestamp -> Binding
addDependency (Binding b ds) d = Binding b (d : ds)

refers :: Timestamp -> Binding -> Bool
refers ts (Binding _ ds) = ts `elem` ds

instance PP Binding where
  pp (Binding bs _) = unwords $
    ["{"]
    <> map (\(k, v) -> k <> ": " <> show v) (reverse bs)
    <> ["}"]

join :: Binding -> Binding -> Maybe Binding
join (Binding b d1) (Binding bs d2) = foldM step (Binding b (d1 <> d2)) bs
  where
    step subst (k,v) =
      case lookup k subst of
        Nothing -> pure $ extend subst k v
        Just v' -> if v == v' then pure subst else Nothing

