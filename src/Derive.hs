{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
module Derive where

-- This is a very inefficient reference interpreter for
--   a Simple Datalog language with Aggregates (SAD)

import Prelude hiding (pred)

import qualified Data.Set as S
import Data.Set (Set)
import qualified MMap as M
import MMap (MMap)
import Data.Maybe
import Data.Function ((&))
import Control.Monad (foldM)

import Types
import Binding (Binding)
import qualified Binding as B
import Core hiding (step)

-- Types --
data Rule         = Rule { body :: [Pattern], result :: [Pattern] } deriving (Eq, Ord, Show)
type RuleZipper   = ([Pattern], Pattern, [Pattern])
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
  , rules   :: Set Rule
  , seen    :: Set Tuple -- not strictly necessary
  }
  deriving (Eq, Show)

type DbFn = Pred -> [Tuple]
--

--
-- operation summary:
--   applyRules : [Rule] -> (t : Tuple) -> DbFn -> Matches
--     find all matches that use t (seminaive)
--   reduceAll : Matches -> MMap Core Value
--     reduce (aggregate) using semigroup instance on Value
--   fixMatches : (t : Tuple) -> Matches -> Matches
--     remove all matches that depend on a tuple whose weight disagrees with t
--   step :: Struct -> Struct
--     roughly `applyRules . fixMatches`
--

-- Boilerplate/Utility --
toTuple (c, w) = Tuple c w
ofTuple (Tuple c w) = (c, w)

positions :: Rule -> [RulePosition]
positions rule@(Rule _ r) = [ (rule, i) | i <- [0 .. length r - 1] ]

dbOf :: Matches -> DbFn
dbOf m =
  let ts = M.toList . reduceAll $ m
   in \k -> map toTuple . filter ((== k) . corePred . fst) $ ts

instance PP Rule where pp = show
instance PP Struct where
  pp Struct{ matches } =
    let reduced  = (map (pp . toTuple) $ M.toList $ reduceAll $ matches)
        matches' = (map (pp . evalAtom) $ S.toList $ toAtoms $ matches)
        -- seen'    = [":"] <> (map show $ S.toList seen)
     in unlines $ ("Struct[" <> show (length reduced) <> "]:") : map ("  " <>) reduced
--

-- Setup --
emptyStruct :: Struct
emptyStruct = Struct S.empty S.empty S.empty

ofRules :: [Rule] -> Struct
ofRules = initRules . (\rs -> emptyStruct { rules = rs }) . S.fromList

-- Process all rules with empty body, remove them.
initRules :: Struct -> Struct
initRules s@Struct{rules} = s { matches = matches', rules = rules' }
  where
    isInit (Rule l _) = null l
    (initializers, rules') = S.partition isInit rules
    matchInitializer rule = [ Match [] (Atom B.empty pos) | pos <- positions rule ]
    matches' = S.fromList $ concatMap matchInitializer initializers
--

-- Core Functions --
applyRules :: Set Rule -> Tuple -> DbFn -> Matches
applyRules rules t db = S.fromList $ concatMap go rules
  where
    go :: Rule -> [Match]
    go rule@(Rule l _) = do
      (deps, b) <- solveQuery db l t
      pos <- positions rule
      pure $ Match deps (Atom b pos)

evalAtom :: Atom -> Tuple
evalAtom (Atom b (Rule _ r, i)) = subPattern b (r !! i)

-- `matches` may (not typically) contain duplicate atoms with different tuple dependencies.
-- This may happen when a query body contains `_` patterns (which do not bind a value).
-- (it does not happen in the common case of distinct rules deriving the same tuple since these are still distinct atoms).
--
-- Reduction should not include these duplicates!
toAtoms :: Matches -> Atoms
toAtoms = S.map atom

reduceAll :: Matches -> MMap Core Value
reduceAll = toAtoms -- project away dependencies
  .> S.toList
  .> map evalAtom   -- must be applied to list
  .> map ofTuple
  .> M.fromList     -- aggregates

-- Remove any match that depends on old weight value of tuple
fixMatches :: Tuple -> Matches -> Matches
fixMatches (Tuple core newWeight) =
     S.filter (deps .> any (\(Tuple c w) -> c == core && w /= newWeight) .> not)
  .> S.filter (deps .> allConsistent)

step :: Struct -> Struct
step s@Struct{ rules, matches } = s
    { matches = matches2
    , seen = seen s <> S.fromList newTuples }
  where
    currentTuples :: [Tuple]
    currentTuples = matches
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
--

-- Rule operations --
findZippers :: Pred -> [Pattern] -> [RuleZipper]
findZippers p = spots [] .> filter valid
  where
    spots _ [] = []
    spots left (pat:right) = (left, pat, right) : spots (pat:left) right
    valid (_, pat, _) = p == patternPred pat

-- seminaive evaluation
-- query = pre <> [target] <> post
-- join old tuples against pre; only the new tuple against target; old and new against post
solveQueryZ :: Tuple -> (Pred -> [Tuple]) -> Binding -> RuleZipper -> [DepBinding]
solveQueryZ t oldDb b0 (pre, at, post) = [([], b0)]
    >>= fold (joinMany oldDb) pre
    >>= joinOne at
    >>= fold (joinMany newDb) post
  where
    newDb pred = if tuplePred t == pred then t : oldDb pred else oldDb pred

    joinMany d b p = mapMaybe (unifyPattern b p) (d . patternPred $ p)
    joinOne pat b  = mapMaybe (unifyPattern b pat) [t]

    fold f = flip $ foldM f

solveQuery :: DbFn -> [Pattern] -> Tuple -> [DepBinding]
solveQuery db p t =
  findZippers (tuplePred t) p
  & concatMap (solveQueryZ t db B.empty)
--

-- External interface --
toMatch :: Tuple -> Match
toMatch (Tuple (Core p vs) w) = Match [] (Atom B.empty (Rule [] [res], 0))
  where
    res = Pattern (CorePattern p (map (TermLit . litOfValue) vs)) (termOfValue w)
    termOfValue = TermLit . litOfValue

addAtom :: Tuple -> Struct -> Struct
addAtom t s = s { matches = S.insert (toMatch t) (matches s) }

-- Iterate step
fixUp :: Int -> Struct -> Struct
fixUp n _ | n < 0 = error "limit reached"
fixUp limit s = let s' = step s in if s == s' then s else fixUp (limit-1) s'

toMomentTuples :: Matches -> [Tuple]
toMomentTuples = reduceAll
  .> M.toList
  .> map toTuple
--

-- Local derivation issues
-- TODO: move to LocalDerive
consistent :: Tuple -> Tuple -> Bool
consistent (LocalTuple e1 p1 _ _) (LocalTuple e2 p2 _ _) =
  (p1 /= p2 || e1 == e2) && isJust (maxScope e1 e2)
consistent _ _ = False

pairWise :: (a -> a -> Bool) -> [a] -> Bool
pairWise p = \case
  [] -> True
  [_] -> True
  (x:y:ys) -> p x y && pairWise p (y:ys)

allConsistent :: [Tuple] -> Bool
allConsistent = pairWise consistent
--

-- not currently used
reduceCore :: Matches -> Core -> Value
reduceCore matches c = w
  where
    w = matches
      & toAtoms
      & S.toList
      & map evalAtom
      & filter ((== c) . core)
      & map weight
      & foldl' (<>) 0
