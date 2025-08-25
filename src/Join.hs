module Join where

import Prelude hiding ( lookup )
import qualified Prelude as P
import Types

import Data.Maybe
import Control.Monad ( foldM )

emptyBinding = Binding []
extend :: Binding -> Var -> Value -> Binding
extend (Binding subst) v l = Binding ((v,l) : subst)
bindLookup k (Binding bs) = P.lookup k bs

toPattern (Atom p ts) = Pattern p ts

unifyPattern :: Foldable t => t BasicTuple -> Pattern -> [Binding]
unifyPattern db (Pattern p ts) = foldr ok [] db
  where
    n = length ts

    ok t acc =
      case ok' t of
        Nothing -> acc
        Just b -> b : acc

    ok' (BasicTuple p' vs) =
      if p == p' && length vs == n then foldM unify emptyBinding (zip ts vs) else Nothing

    unify subst (TermVar v, l) = Just (extend subst v l)
    unify subst (TermLit l, v) = if valueOfLit l == v then Just subst else Nothing
    unify _ _ = error $ "invalid pattern" <> show p

bjoin :: Binding -> Binding -> Maybe Binding
bjoin b (Binding bs) = foldM step b bs
  where
    step subst (k,v) =
      case bindLookup k subst of
        Nothing -> pure $ extend subst k v
        Just v' -> if v == v' then pure subst else Nothing

bjoins :: [Binding] -> [Binding] -> [Binding]
bjoins as bs = flip concatMap as (\a -> mapMaybe (bjoin a) bs)

joins :: Foldable t => t BasicTuple -> [Pattern] -> [Binding]
joins db ps = foldl bjoins [emptyBinding] (map (unifyPattern db) ps)

subTerm :: Binding -> Term -> Value
subTerm b (TermVar v) =
  case (bindLookup v b) of
    Nothing -> error $ "missing key: " <> v
    Just x -> x
subTerm _ (TermLit l) = valueOfLit l
subTerm _ _ = error "todo"

substitute :: Binding -> Pattern -> BasicTuple
substitute b (Pattern p ts) = BasicTuple p (map (subTerm b) ts)
