module LocalDerive where

import qualified Data.Set as S
import Data.Set (Set)
import qualified MMap as M
import MMap (MMap)
import Data.Maybe
import Data.List
import Control.Monad (foldM)

import Types
import Binding (Binding)
import qualified Binding as B
import Core hiding (step, fresh, freshVar)
import Derive

consistent :: Tuple -> Tuple -> Bool
consistent (LocalTuple e1 p1 _ _) (LocalTuple e2 p2 _ _) =
  (p1 /= p2 || e1 == e2) && isJust (maxScope e1 e2)
consistent _ _ = False

pairWise :: (a -> a -> Bool) -> [a] -> Bool
pairWise p = \case
  [] -> True
  [_] -> True
  (x:y:ys) -> p x y && pairWise p (y:ys)

allConsistent :: Set Tuple -> Bool
allConsistent = S.toList .> pairWise consistent

fresh :: Counter m => m Int
fresh = takeCounter

freshVar :: Counter m => m Term
freshVar = do
  v <- fresh
  pure $ TermVar ("v" <> show v)

-- make the rule match moment-tuples
-- add scope, id vars to each lhs pattern
-- output semi-moment-tuples:
--   scope: need to modify rhs computation to apply maximumScope to tuples in DepBinding
--   id: not needed before aggregation
-- after aggregation, output moment-tuples:
--   id: logically a set of atoms?
localize :: Counter m => Rule -> m Rule
localize (Rule l r) = do
    (vs, l') <- unzip <$> mapM fix2 l
    r' <- mapM (fix1 vs) r
    pure $ Rule l' r'
  where
    maxTerm vs = TermFn "maxScope" vs
    fix1 svars (Pattern (CorePattern pred vs) w) = do
      pure $ Pattern (CorePattern pred (maxTerm svars : TermLit (LitMoment [] Pre) : vs)) w
    fix2 (Pattern (CorePattern pred vs) w) = do
      v1 <- freshVar
      pure $ (v1, Pattern (CorePattern pred (v1 : blank : vs)) w)
