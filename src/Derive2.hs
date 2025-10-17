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
type Tuple        = BasicTuple
type Core         = Tuple
type WT           = Tuple -- with weight; aggregated
type WT'          = (Core, Value)

type QueryPattern = [Pattern]
type QueryResult  = [Pattern]
data Rule         = Rule QueryPattern QueryResult
  deriving (Eq, Ord, Show)
type RuleZipper   = (QueryPattern, Pattern, QueryPattern)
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
  , seen :: Set WT'
  , rules :: [Rule] }
  deriving (Eq, Show)

{-

TODO: update this

operation summary:
  applyRules :: [Rule] -> WT -> DbFn -> Matches
  reduce :: Matches -> Core -> Value
  [x] fixMatches :: WT -> Matches -> Matches
  step :: Struct -> Struct
-}

unitTuple = BasicTuple "" []

toMatch :: Tuple -> Act
toMatch (BasicTuple p vs) = Act [] B.empty (Rule [] [Pattern p (map (TermLit . litOfValue) vs)], 0)

toAtom (Act _ b p) = (b, p)
toAtoms :: Matches -> Atoms
toAtoms = S.map toAtom

emptyStruct = Struct S.empty S.empty []
ofRules = Struct S.empty S.empty

type DbFn = Pred -> [Tuple]

toTuple :: (Core, Value) -> WT
toTuple (BasicTuple pred vs, w) = BasicTuple pred (vs <> [w])

ofTuple :: WT -> (Core, Value)
ofTuple (BasicTuple pred vs') = (BasicTuple pred vs, w)
  where
    vs = init vs'
    w = last vs'

core = fst . ofTuple
weight = snd . ofTuple

positions :: Rule -> [RulePosition]
positions rule@(Rule _ r) = [ (rule, i) | i <- [0 .. length r - 1] ]

initRules :: Struct -> Struct
initRules s@Struct{rules} = s { matches = matches', rules = rules' }
  where
    (initializers, rules') = partition isInit rules
    matchInitializer rule = [ Act [] B.empty pos | pos <- positions rule ]
    matches' = S.fromList $ concatMap matchInitializer initializers
    isInit (Rule l _) = null l

applyRules :: [Rule] -> WT' -> DbFn -> Matches
applyRules rules t' db = S.fromList $ concatMap go rules
  where
    t = toTuple t'
    go :: Rule -> [Act]
    go rule@(Rule l _) = do
      (deps, b) <- (solveQuery' db l t :: [([WT], Binding)])
      -- dep <- deps
      pos <- positions rule
      pure $ Act deps b pos

evalAtom :: Atom -> (Core, Value)
evalAtom (b, (Rule _ r, i)) = ofTuple $ substitute b (r !! i)

reduce :: Matches -> Core -> Value
reduce matches c = w
  where
    w = matches
      & toAtoms  -- *must* do this before list conversion; set contains duplicates
      & S.toList
      & map evalAtom
      & filter ((== c) . fst)
      & map snd
      & foldl' (<>) 0

reduceAll :: Matches -> Map Core Value
reduceAll matches = matches
  & toAtoms
  & S.toList
  & map evalAtom
  & M.fromList    -- aggregates

dbOf :: Matches -> DbFn
dbOf m =
  let ts = M.toList . reduceAll $ m
   in \k -> map toTuple . filter ((== k) . tuplePred . fst) $ ts

fixMatches :: WT' -> Matches -> Matches
fixMatches (ct, wt) = S.filter ok
  where
    ok (Act ts _ _) = not $ any (\(c, w) -> c == ct && w /= wt) (map ofTuple ts)
    -- ok (t', _) = let (c, w) = ofTuple t' in c /= ct || w == wt

step :: Struct -> Struct
step s = s
    { matches = matches2
    , seen = seen s <> S.fromList pairs }
  where
    matches1 = foldl' (flip fixMatches) (matches s) pairs
    --db = dbOf matches1
    -- TODO: this is not obviously correct
    matches2 = foldl' (\m t -> m <> applyRules (rules s) t (dbOf m)) matches1 pairs
    pairs = s
      & matches
      & reduceAll
      & M.toList
      & filter (not . (`elem` (seen s)))

-- external interface to add Tuple as an Atom
addAtom :: BasicTuple -> Struct -> Struct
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
solveQueryZ' :: Tuple -> (Pred -> [BasicTuple]) -> Binding -> RuleZipper -> [DepBinding]
solveQueryZ' t db b0 (pre, target, post) = result
  where
    newPred = tuplePred t
    result = [([], b0)] & fold joinOld pre & concatMap fixF & fold joinNew post

    joinOld b p@(Pattern pred _) = mapMaybe (unifyPattern' b p) (db pred)
    fixF b = maybeToList $ unifyPattern' b target t
    joinNew b p@(Pattern pred _) | pred == newPred = mapMaybe (unifyPattern' b p) (t : db pred)
    joinNew b p = joinOld b p

    fold f  = flip $ foldl' (fix f)
    fix f bs p = do
      b <- bs
      f b p

solveQuery' :: DbFn -> QueryPattern -> Tuple -> [DepBinding]
solveQuery' db p t =
  findZippers (tuplePred t) p
  & concatMap (solveQueryZ' t db B.empty)

ppp :: PP a => a -> IO ()
ppp = putStrLn . pp

instance PP Rule where pp = show
instance PP Struct where
  pp Struct{matches, seen} = unlines $
    (map (pp . evalAtom) $ S.toList $ toAtoms $ matches)
    -- <> [":"] <> (map show $ S.toList seen)

-- TODO:
-- fix comment
-- ? normalize matches
-- handle guarded negation
--   syntax, "zero" across monoids
-- unify the databases
--   boolean aggregate
