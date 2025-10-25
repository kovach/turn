module LocalDerive where

import qualified Data.Set as S
import Data.Set (Set)
import qualified MMap as M
import MMap (MMap(..))
import Data.Maybe
import Data.List
import Data.Function ((&))
import Control.Monad (foldM)

import Types
import Binding (Binding)
import qualified Binding as B
import Core hiding (step)
import Derive

scopeLE :: Scope -> Scope -> Bool
scopeLE = isSuffixOf

maxScope :: Scope -> Scope -> Maybe Scope
maxScope s t | scopeLE s t = Just t
maxScope s t | scopeLE t s = Just s
maxScope _ _ = Nothing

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

maximumScope :: [Scope] -> Maybe Scope
maximumScope [] = Nothing
maximumScope (x:xs) = foldM maxScope x xs

-- make the rule match moment-tuples
-- add scope, id vars to each lhs pattern
-- output semi-moment-tuples:
--   scope: need to modify rhs computation to apply maximumScope to tuples in DepBinding
--   id: not needed before aggregation
-- after aggregation, output moment-tuples:
--   id: logically a set of atoms?
localize :: Rule -> Rule
localize = result
  where
    result = undefined
    lhs ps = undefined
