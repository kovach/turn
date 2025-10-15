{-# LANGUAGE PatternSynonyms #-}
module Derive where

import Prelude hiding (pred)

import qualified Data.Set as S
import Data.Set (Set)
import qualified MMap as M
import MMap (Map(..))
import Data.Maybe
import Data.Function ((&))

import Types
import Binding (Binding)
import qualified Binding as B
import Core

type Tuple = BasicTuple
type Weight = Value
data WeightedTuple = WeightedTuple
  { core :: Tuple
  , weight :: Weight }
type RuleBinding = (Binding, Id) -- rule id
data Atom = Atom RuleBinding WeightedTuple

type QueryPattern = [Pattern]
type QueryResult = [Pattern]
data Rule = Rule Id QueryPattern QueryResult
type RuleZipper = (QueryPattern, Pattern, QueryPattern)

findZippers :: Pred -> [Pattern] -> [RuleZipper]
findZippers pred ps0 = go [] ps0
  where
    go _ [] = []
    go left (p:ps) | patternPred p == pred = (left, p, ps) : go (p : left) ps
    go left (p:ps) = go (p:left) ps

toTuple (WeightedTuple (BasicTuple pred vs) w) = BasicTuple pred (vs <> [w])
ofTuple (BasicTuple pred vs') = WeightedTuple (BasicTuple pred vs) w
  where
    vs = init vs'
    w = last vs'

maybe2list (Just x) = [x]
maybe2list _ = []

-- seminaive evaluation
-- query = pre <> [target] <> post
-- join old tuples against pre; only the new tuple against target; old and new against post
solveQueryZ :: RuleZipper -> WeightedTuple -> (Pred -> [BasicTuple]) -> Binding -> [Binding]
solveQueryZ (pre, target, post) wt db b0 = result
  where
    t@(BasicTuple newPred _) = toTuple wt
    result = [b0] & fold joinOld pre & concatMap fixF & fold joinNew post

    joinOld b p@(Pattern pred _) = mapMaybe (unifyPattern b p) (db pred)
    fixF b = maybe2list $ unifyPattern b target t
    joinNew b p@(Pattern pred _) | pred == newPred = mapMaybe (unifyPattern b p) (t : db pred)
    joinNew b p = joinOld b p

    fold f  = flip $ foldl' (fix f)
    fix f bs p = do
      b <- bs
      f b p

solveQuery :: (Pred -> [BasicTuple]) -> QueryPattern -> WeightedTuple -> [Binding]
solveQuery db p wt =
  findZippers (tuplePred (toTuple wt)) p &
    concatMap (\z -> solveQueryZ z wt db B.empty)

type Atoms = Map Tuple (Set (RuleBinding, Weight))

data Struct = Struct
  { atoms :: Atoms
  , rules :: [Rule]
  , aggregators :: Pred -> Weight -> Weight -> Weight
  }

-- todo: other ops
reduce :: Atoms -> Tuple -> WeightedTuple
reduce atoms t =
    let w = S.foldl' plus (ValInt 0) (fromJust $ M.lookup t atoms)
    in WeightedTuple t w
  where
    plus (ValInt i) (_, ValInt j) = ValInt (i+j)

dbOf :: Atoms -> Pred -> [BasicTuple]
dbOf atoms p =
  let keys = M.keys atoms & filter ((== p) . tuplePred)
  in map (toTuple . reduce atoms) keys

checkMerge :: Atoms -> Atoms -> (Atoms, [(WeightedTuple, WeightedTuple)])
checkMerge old new = undefined

handleWeighted :: Struct -> WeightedTuple -> Atoms
handleWeighted Struct{ atoms, rules } wt = result
  where
    db = dbOf atoms
    result :: Atoms
    result = mconcat $ map go rules
    go (Rule rid query result) =
      let bs = solveQuery db query wt
       in mconcat $ map (fixB rid result) bs
    fixB rid result b = M.fromList $ map (\p -> (
      let WeightedTuple t w = ofTuple $ substitute b p
       in (t, S.singleton ((b, rid), w)))) result

{-

externally provided functions:
  solveQuery :: WeightedTuple -> Rule -> [Binding]
  core :: WeightedTuple -> Tuple

This module implements a datalog engine with the following transition semantics
state:
  atoms :: Map Tuple (Set (RBinding, Weight))
  -- this is the only externally visible component
  aggregates (view on atoms) :: Map Tuple WeightedTuple
  dependencies :: Map WeightedTuple -> RBinding
  atomWorklist :: Set Atom
  addWorklist :: Set WeightedTuple
  delWorklist :: Set WeightedTuple

context:
  aggregators :: Predicate -> Weight -> Weight -> Weight
  rules: Set Rule

transition requirements:
  to handle an element of atomWorklist (atom = (, idBinding, add|delete):
    old := aggregates (core atom)
    either add or delete it from atoms
    weights := atoms tuple
    new := apply aggregation function associated with the tuple's predicate (from aggregators) to the set of weights
    if the weight changed:
      queue delete old
      queue add new
  to handle an element of delWorklist (w :: WeightedTuple):
    retract each binding in `dependencies w` (also removing it from dependencies)
    ! filter the addWorklist to remove any occurrence of w
    remove `core w` from aggregates
  to handle an element of addWorklist (w :: WeightedTuple)
    for each rule-set(w):
      assertBinding
    insert tuple in aggregates

  retract-binding binding:
  assert-binding rule binding:
    for pattern in rule.head:
      addAtom (subst binding pattern)

  to compute a transition:
    handle everything in atomWorklist
    handle everything in delWorklist
    handle everything in addWorklist

  issues:
    "filter the addWorklist to remove any occurrence of w"
      let's formalize the conflict here (is it needed for correctness?)
      formalzing convergence seems hard unless each weight is monotone
        (but we want sums)
        a sum is really a set of entries
          but we don't know that those sets increase (what if a min-query update generates a new entry and removes an old one)
        we really want non-monotonicity
          card/index C I, max-index I --- top-card C
          [ location X Y --- covered Y. not(covered) C --- top-card C ]
        ! as soon as you capture the agg-value of a query, stops being monotone
          e.g. to monotone capture a min query, you need a K-relation query like `distance A B * distance B C` (which carries over the (d1+d2) to the result)

  when a weight is updated, delete the old

-}


