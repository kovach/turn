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
type Tuple = BasicTuple
type Core = Tuple
type WT = Tuple -- with weight; aggregated
type RulePosition = (Rule, Int) -- int refers to position in output for rules with multiple results
type Atom = (Binding, RulePosition) -- rather than a multiset of tuples, we build a set of tuples with these identities attached
type Atoms = Set Atom
type Match = (WT, Atom)
type Matches = Set Match

type QueryPattern = [Pattern]
type QueryResult = [Pattern]
data Rule = Rule QueryPattern QueryResult
  deriving (Eq, Ord, Show)
type RuleZipper = (QueryPattern, Pattern, QueryPattern)

data Struct = Struct
  { matches :: Matches
  , seen :: Set (Core, Value)
  , rules :: [Rule] }
  deriving (Eq, Show)

{-

TODO: update this

add a : atom, insert
del a : atom, delete
add t : tuple
  add each (rules t)
del t : tuple
  remove each (reacted t)
process c \in disturbed:
  new : WT = (reduce atoms c)
  if not (new \in seen)
    del each (snd pair : atom | pair <- reacted reactions core, fst pair != new)
    add each (rules new)

operation summary:
  atom2tuple :: Rules -> Atom -> Tuple
  [x] reduce :: Atoms -> Core -> WT
  [x] reacted :: Core -> Set (Tuple, Atom)
  process :: Core ->  -> Struct
  [x] core :: WT -> Core
  [x] weight :: WT -> Value

  [x] applyRules :: [Rule] -> WT -> Db -> Matches
  [x] reduce :: Matches -> Core -> Value
  [x] fixMatches :: WT -> Matches -> Matches
  step :: Struct -> Struct
-}

unitTuple = BasicTuple "" []
toMatch :: Tuple -> Match
toMatch (BasicTuple p vs) = (unitTuple, (B.empty, (Rule [] [Pattern p (map (TermLit . litOfValue) vs)], 0)))

toAtoms :: Matches -> Atoms
toAtoms = S.map snd

emptyStruct = Struct S.empty S.empty []
ofRules = Struct S.empty S.empty

type DbFn = Pred -> [Tuple]

enumerate xs = zip [0..] xs

positions :: Rule -> [RulePosition]
positions rule@(Rule _ r) = [ (rule, i) | i <- [0 .. length r - 1] ]
applyRules :: [Rule] -> WT -> DbFn -> Matches
applyRules rules t db = S.fromList $ concatMap go rules
  where
    go :: Rule -> [Match]
    go rule@(Rule l _) = do
      (deps, b) <- (solveQuery' db l t :: [([WT], Binding)])
      dep <- deps
      pos <- positions rule
      pure (dep, (b, pos))

toTuple :: (Core, Value) -> WT
toTuple (BasicTuple pred vs, w) = BasicTuple pred (vs <> [w])

ofTuple :: WT -> (Tuple, Value)
ofTuple (BasicTuple pred vs') = (BasicTuple pred vs, w)
  where
    vs = init vs'
    w = last vs'

core = fst . ofTuple
weight = snd . ofTuple

atomEval :: Atom -> (Core, Value)
atomEval (b, (Rule _ r, i)) = ofTuple $ substitute b (r !! i)

reduce :: Matches -> Core -> Value
reduce matches c = w
  where
    w = matches
      & toAtoms  -- *must* do this before list conversion; set contains duplicates
      & S.toList
      & map atomEval
      & filter ((== c) . fst)
      & map snd
      & foldl' (<>) 0

dbOf :: Matches -> DbFn
dbOf m =
  let ts = M.toList . reduceAll $ m
   in \k -> map toTuple . filter ((== k) . tuplePred . fst) $ ts

reduceAll :: Matches -> Map Core Value
reduceAll matches = matches
  & toAtoms
  & S.toList
  & map atomEval
  & M.fromList

fixMatches :: WT -> Matches -> Matches
fixMatches t = S.filter ok
  where
    (ct, wt) = ofTuple t
    ok (t', _) = let (c, w) = ofTuple t' in c /= ct || w == wt

step :: Struct -> Struct
step s = s
    { matches = matches2
    , seen = seen s <> S.fromList pairs }
  where
    matches2 = foldl' (\m t -> m <> applyRules (rules s) t db) matches1 tuples
    db = dbOf matches1
    matches1 = foldl' (flip fixMatches) (matches s) tuples
    tuples = map toTuple pairs
    pairs = s
      & matches
      & reduceAll
      & M.toList
      & filter (not . (`elem` (seen s)))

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
solveQueryZ' :: RuleZipper -> Tuple -> (Pred -> [BasicTuple]) -> Binding -> [DepBinding]
solveQueryZ' (pre, target, post) t db b0 = result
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
  findZippers (tuplePred t) p &
    concatMap (\z -> solveQueryZ' z t db B.empty)

initRules :: Struct -> Struct
initRules s@Struct{rules} = s { matches = matches', rules = rules' }
  where
    (initializers, rules') = partition isInit rules
    matchInitializer rule = [ (unitTuple, (B.empty, pos)) | pos <- positions rule ]
    matches' = S.fromList $ concatMap matchInitializer initializers
    isInit (Rule l _) = null l

ppp :: PP a => a -> IO ()
ppp = putStrLn . pp

instance PP Rule where pp = show
instance PP Struct where
  pp Struct{matches, seen} = unlines $
    (map (pp . atomEval) $ S.toList $ toAtoms $ matches)
    -- <> [":"] <> (map show $ S.toList seen)
