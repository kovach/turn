{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
module Derive2 where

import Prelude hiding (pred)

import qualified Data.Set as S
import Data.Set (Set)
import qualified MMap as M
import MMap (Map(..))
import Data.Maybe
import Data.List
import Data.Function ((&))

import Types
import Binding (Binding)
import qualified Binding as B
import Core hiding (step)

-- Types --
type WT           = Tuple -- with weight; aggregated

type Patterns  = [Pattern]
data Rule         = Rule Patterns Patterns
  deriving (Eq, Ord, Show)
type RuleZipper   = (Patterns, Pattern, Patterns)
type RulePosition = (Rule, Int) -- int refers to position in output for rules with multiple results

type Atom         = (Binding, RulePosition) -- rather than a multiset of tuples, we build a set of tuples with these identities attached
-- Rule activation `Act tuples binding (rule, n)`:
--   *binding* grounds the body of *rule*;
--     matching *tuples* in db;
--   *n* is a position in the conclution of *rule*
data Act          = Act [WT] Binding RulePosition
  deriving (Eq, Show, Ord)
type Atoms        = Set Atom
type Matches      = Set Act

data Struct = Struct
  { matches :: Matches
  , seen :: Set WT
  , rules :: [Rule] }
  deriving (Eq, Show)

{-

TODO: update this

operation summary:
  applyRules :: [Rule] -> WT -> DbFn -> Matches
  reduce :: Matches -> Core -> Value
  fixMatches :: WT -> Matches -> Matches
  step :: Struct -> Struct
-}

termOfValue = TermLit . litOfValue

toMatch :: Tuple -> Act
toMatch (Tuple (Core p vs) w) = Act [] B.empty (Rule [] [Pattern (CorePattern p (map (TermLit . litOfValue) vs)) (termOfValue w)], 0)

toAtom (Act _ b p) = (b, p)
toAtoms :: Matches -> Atoms
toAtoms = S.map toAtom

emptyStruct = Struct S.empty S.empty []
ofRules = Struct S.empty S.empty

type DbFn = Pred -> [Tuple]

core (Tuple c _) = c
weight (Tuple _ w) = w

positions :: Rule -> [RulePosition]
positions rule@(Rule _ r) = [ (rule, i) | i <- [0 .. length r - 1] ]

initRules :: Struct -> Struct
initRules s@Struct{rules} = s { matches = matches', rules = rules' }
  where
    (initializers, rules') = partition isInit rules
    matchInitializer rule = [ Act [] B.empty pos | pos <- positions rule ]
    matches' = S.fromList $ concatMap matchInitializer initializers
    isInit (Rule l _) = null l

applyRules :: [Rule] -> WT -> DbFn -> Matches
applyRules rules t db = S.fromList $ concatMap go rules
  where
    go :: Rule -> [Act]
    go rule@(Rule l _) = do
      (deps, b) <- (solveQuery' db l t :: [([WT], Binding)])
      -- dep <- deps
      pos <- positions rule
      pure $ Act deps b pos

evalAtom :: Atom -> Tuple
evalAtom (b, (Rule _ r, i)) = substitute' b (r !! i)

reduce :: Matches -> Core -> Value
reduce matches c = w
  where
    w = matches
      & toAtoms  -- *must* do this before list conversion; set contains duplicates
      & S.toList
      & map evalAtom
      & filter ((== c) . core)
      & map weight
      & foldl' (<>) 0

toTuple = uncurry Tuple
ofTuple (Tuple c w) = (c, w)

reduceAll :: Matches -> Map Core Value
reduceAll matches = matches
  & toAtoms
  & S.toList
  & map evalAtom
  & map ofTuple
  & M.fromList    -- aggregates

dbOf :: Matches -> DbFn
dbOf m =
  let ts = M.toList . reduceAll $ m
   in \k -> map toTuple . filter ((== k) . corePred . fst) $ ts

fixMatches :: WT -> Matches -> Matches
fixMatches (Tuple ct wt) = S.filter ok
  where
    ok (Act ts _ _) = not $ any (\(c, w) -> c == ct && w /= wt) (map ofTuple ts)

step :: Struct -> Struct
step s@Struct{ rules, matches } = s
    { matches = matches2
    , seen = seen s <> S.fromList pairs }
  where
    matches1 = foldl' (flip fixMatches) matches pairs
    -- TODO: this is not obviously correct
    matches2 = foldl' (\m t -> m <> applyRules rules t (dbOf m)) matches1 pairs
    pairs =
      matches
      & reduceAll
      & M.toList
      & map toTuple
      & filter (not . (`elem` (seen s)))

-- external interface to add Tuple as an Atom
addAtom :: Tuple -> Struct -> Struct
addAtom t s = s { matches = S.insert (toMatch t) (matches s) }

-- Query Logic --
findZippers :: Pred -> [Pattern] -> [RuleZipper]
findZippers pred ps0 = go [] ps0
  where
    go _ [] = []
    go left (p:ps) | patternPred p == pred = (left, p, ps) : go (p : left) ps
    go left (p:ps) = go (p:left) ps

-- seminaive evaluation
-- query = pre <> [target] <> post
-- join old tuples against pre; only the new tuple against target; old and new against post
solveQueryZ' :: Tuple -> (Pred -> [Tuple]) -> Binding -> RuleZipper -> [DepBinding]
solveQueryZ' t db b0 (pre, target, post) = result
  where
    newPred = tuplePred t
    result = [([], b0)] & fold joinOld pre & concatMap fixF & fold joinNew post

    joinOld b p = mapMaybe (unifyPattern b p) (db $ patternPred p)
    fixF b = maybeToList $ unifyPattern b target t
    joinNew b p@(Pattern (CorePattern pred _) _) | pred == newPred = mapMaybe (unifyPattern b p) (t : db pred)
    joinNew b p = joinOld b p

    fold f  = flip $ foldl' (fix f)
    fix f bs p = do
      b <- bs
      f b p

solveQuery' :: DbFn -> Patterns -> Tuple -> [DepBinding]
solveQuery' db p t =
  findZippers (tuplePred t) p
  & concatMap (solveQueryZ' t db B.empty)

ppp :: PP a => a -> IO ()
ppp = putStrLn . pp

instance PP Rule where pp = show
instance PP Struct where
  pp Struct{matches, seen} = unlines $
    (map (pp . toTuple) $ M.toList $ reduceAll $ matches)
    -- (map (pp . evalAtom) $ S.toList $ toAtoms $ matches)
    -- <> [":"] <> (map show $ S.toList seen)

-- TODO:
-- fix comment
-- handle guarded negation
--   syntax, "zero" across monoids
-- unify the databases
--   boolean aggregate
-- local evaluation
-- ? derive episodes
