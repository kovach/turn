{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
module Derive where

import Prelude hiding (pred)

import qualified Data.Set as S
import Data.Set (Set)
import qualified MMap as M
import MMap (MMap(..))
import Data.Maybe
import Data.List
import Data.Function ((&))

import Types
import Binding (Binding)
import qualified Binding as B
import Core hiding (step)

-- Types --
type Patterns     = [Pattern]
data Rule         = Rule { body :: Patterns, result :: Patterns }
  deriving (Eq, Ord, Show)
type RuleZipper   = (Patterns, Pattern, Patterns)

-- Rules can contain several patterns in the conclusion, referred to by an int
type RulePosition = (Rule, Int)
-- Unaggregated tuple with identity (the binding and rule that produced it)
data Atom         = Atom Binding RulePosition deriving (Eq, Show, Ord)
-- `deps` were matched to produce `atom`
data Match        = Match { deps :: [Tuple], atom :: Atom } deriving (Eq, Show, Ord)
type Atoms        = Set Atom
type Matches      = Set Match

data Struct = Struct
  { matches :: Matches
  -- not necessary
  , seen :: Set Tuple
  , rules :: [Rule] }
  deriving (Eq, Show)

{-

TODO: update this

operation summary:
  -- find all matches that use t
  applyRules : [Rule] -> (t : Tuple) -> DbFn -> Matches
  -- reduce set of activations
  reduceAll : Matches -> MMap Core Value
  -- remove all matches that depend on a tuple whose weight disagrees with t
  fixMatches : (t : Tuple) -> Matches -> Matches
  -- roughly `applyRules . fixMatches`
  step :: Struct -> Struct
-}

termOfValue = TermLit . litOfValue

toMatch :: Tuple -> Match
toMatch (Tuple (Core p vs) w) = Match [] (Atom B.empty (Rule [] [res], 0))
  where
    res = Pattern (CorePattern p (map (TermLit . litOfValue) vs)) (termOfValue w)

-- Matches may (not typically) contain duplicate atoms with different tuple dependencies.
-- This may happen when a query body contains `_` patterns which do not bind a value.
toAtoms :: Matches -> Atoms
toAtoms = S.map atom

emptyStruct = Struct S.empty S.empty []
ofRules = initRules . Struct S.empty S.empty

type DbFn = Pred -> [Tuple]

positions :: Rule -> [RulePosition]
positions rule@(Rule _ r) = [ (rule, i) | i <- [0 .. length r - 1] ]

-- Process all rules with empty body, remove them
initRules :: Struct -> Struct
initRules s@Struct{rules} = s { matches = matches', rules = rules' }
  where
    isInit (Rule l _) = null l
    (initializers, rules') = partition isInit rules
    matchInitializer rule = [ Match [] (Atom B.empty pos) | pos <- positions rule ]
    matches' = S.fromList $ concatMap matchInitializer initializers

applyRules :: [Rule] -> Tuple -> DbFn -> Matches
applyRules rules t db = S.fromList $ concatMap go rules
  where
    go :: Rule -> [Match]
    go rule@(Rule l _) = do
      (deps, b) <- (solveQuery db l t :: [([Tuple], Binding)])
      pos <- positions rule
      pure $ Match deps (Atom b pos)

evalAtom :: Atom -> Tuple
evalAtom (Atom b (Rule _ r, i)) = substitute' b (r !! i)

toTuple (c, w) = Tuple c w
ofTuple (Tuple c w) = (c, w)

reduceAll :: Matches -> MMap Core Value
reduceAll = toAtoms
  .> S.toList
  .> map evalAtom
  .> map ofTuple
  .> M.fromList    -- aggregates

toMomentTuples :: Matches -> [Tuple]
toMomentTuples = reduceAll
  .> M.toList
  .> map (\(Core pred vs, w) -> (Core pred (ValEpisode [] : ValMoment [] Pre : vs),w))
  .> map toTuple

dbOf :: Matches -> DbFn
dbOf m =
  let ts = M.toList . reduceAll $ m
   in \k -> map toTuple . filter ((== k) . corePred . fst) $ ts

-- remove activations that depend on old weight value of tuple
fixMatches :: Tuple -> Matches -> Matches
fixMatches (Tuple ct wt) = S.filter $ \(Match ts _) ->
  not $ any (\(c, w) -> c == ct && w /= wt) (map ofTuple ts)

step :: Struct -> Struct
step s@Struct{ rules, matches } = s
    { matches = matches2
    , seen = seen s <> S.fromList newTuples }
  where
    currentTuples :: [Tuple]
    currentTuples =
      matches
      & reduceAll
      & M.toList
      & map toTuple
    newTuples = currentTuples
      & filter (not . (`elem` (seen s)))
    matches1 = foldl' (flip fixMatches) matches currentTuples
    -- TODO: this is not obviously correct
    matches2 = foldl' processTuple matches1 newTuples
    processTuple :: Matches -> Tuple -> Matches
    processTuple m t = m <> applyRules rules t (dbOf m)

fixUp :: Int -> Struct -> Struct
fixUp n _ | n < 0 = error "limit reached"
fixUp limit s = let s' = step s in if s == s' then s else fixUp (limit-1) s'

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
solveQueryZ :: Tuple -> (Pred -> [Tuple]) -> Binding -> RuleZipper -> [DepBinding]
solveQueryZ t db b0 (pre, target, post) = result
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

solveQuery :: DbFn -> Patterns -> Tuple -> [DepBinding]
solveQuery db p t =
  findZippers (tuplePred t) p
  & concatMap (solveQueryZ t db B.empty)

ppp :: PP a => a -> IO ()
ppp = putStrLn . pp

instance PP Rule where pp = show
instance PP Struct where
  pp Struct{matches, seen} =
    let reduced  = (map (pp . toTuple) $ M.toList $ reduceAll $ matches)
        matches' = (map (pp . evalAtom) $ S.toList $ toAtoms $ matches)
        seen'    = [":"] <> (map show $ S.toList seen)
        indent x = "  " <> x
     in unlines $ "Struct:" : map indent reduced

-- unit tests
-- use floq parser
-- ? handle guarded negation
--   syntax, "zero" across monoids
-- unify the databases
--   test
-- local evaluation
--   and foo.bar syntax

-- not used:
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
