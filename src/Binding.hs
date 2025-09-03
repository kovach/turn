module Binding where

import Prelude hiding ( lookup )
import qualified Prelude as P
import Control.Monad ( foldM )

import Types

newtype Binding = Binding [(Var, Value)]
  deriving (Eq, Ord)
empty = Binding []

extend :: Binding -> Var -> Value -> Binding
extend (Binding subst) v l = Binding ((v,l) : subst)
lookup :: Var -> Binding -> Maybe Value
lookup k (Binding bs) = P.lookup k bs

instance Show Binding where
  show (Binding bs) = unwords $
    ["{"]
    <> map (\(k, v) -> k <> ": " <> show v) (reverse bs)
    <> ["}"]

join :: Binding -> Binding -> Maybe Binding
join b (Binding bs) = foldM step b bs
  where
    step subst (k,v) =
      case lookup k subst of
        Nothing -> pure $ extend subst k v
        Just v' -> if v == v' then pure subst else Nothing

