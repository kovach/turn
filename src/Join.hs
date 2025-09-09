{-# LANGUAGE PatternSynonyms #-}
module Join where

import Control.Monad.State
import Data.Maybe
import Data.List ( find )

import Types
import Binding (Binding(..))
import qualified Binding as B
import Episode

addParentScope :: Scope -> BasicTuple -> BasicTuple
addParentScope s (BasicTuple p vs) = BasicTuple p (ValScope s : vs)

addScopeId :: Scope -> BasicTuple -> BasicTuple
addScopeId s (BasicTuple p vs) = BasicTuple p (ValScope s : vs)

addStage :: Stage -> BasicTuple -> BasicTuple
addStage s (BasicTuple p vs) = BasicTuple p (ValInt s : vs)

pattern ObjectTuple pred par vs = BasicTuple pred (ValScope par : vs)
pattern MomentTuple pred par it stage vs = BasicTuple pred (ValScope par : ValScope it : ValInt stage : vs)

-- tuple format:
-- predicate [ parentScope, ... values ]
insert :: MonadState (DbStateRec Db) m => Scope -> BasicTuple -> m ()
insert sc t = do
  i <- fresh
  modify $ \s -> s { db = DbEntry i (addParentScope sc t) : db s }

-- moment format:
-- predicate [ parentScope, currentScope, stage marker, ... values ]
insertMoment :: MonadState (DbStateRec Db) m => Stage -> Scope -> BasicTuple -> m Scope
insertMoment st parent t = do
  name <- freshMomentId "todo"
  let scopeId = name : parent
  insert parent (addScopeId scopeId $ addStage st $ t)
  pure scopeId

delete :: MonadState (DbStateRec Db) m => Timestamp -> m BasicTuple
delete ts = do
  d <- gets db
  let Just t = find (\t -> timestamp t == ts) d
  modify $ \dbs -> dbs { db = filter (\t -> timestamp t /= ts) d }
  pure (entryTuple t)

unifyVal :: Binding -> Term -> Value -> Maybe Binding
unifyVal subst (TermVar var) v =
  case B.lookup var subst of
    Nothing -> Just (B.extend subst var v)
    Just v' -> if v' == v then Just subst else Nothing
unifyVal subst (TermLit l) v = if valueOfLit l == v then Just subst else Nothing
unifyVal _ t _ = error $ "invalid pattern" <> show t

unifyPattern1 :: Binding -> BasicTuple -> Pattern -> Maybe Binding
unifyPattern1 b (BasicTuple p' vs) (Pattern p ts) =
    if p == p'
       && length vs == length ts
    then foldM unify b (zip ts vs)
    else Nothing
  where
    unify subst (TermVar v, l) = Just (B.extend subst v l)
    unify subst (TermLit l, v) = if valueOfLit l == v then Just subst else Nothing
    unify _ _ = error $ "invalid pattern" <> show p

unifyPattern :: Foldable t => t BasicTuple -> Pattern -> [Binding]
unifyPattern db (Pattern p ts) = foldr ok [] db
  where
    n = length ts

    ok t acc =
      case ok' t of
        Nothing -> acc
        Just b -> b : acc

    ok' (BasicTuple p' vs) =
      if p == p' && length vs == n then foldM unify B.empty (zip ts vs) else Nothing

    unify subst (TermVar v, l) = Just (B.extend subst v l)
    unify subst (TermLit l, v) = if valueOfLit l == v then Just subst else Nothing
    unify _ _ = error $ "invalid pattern" <> show p

-- succeeds if value scope is a prefix of term scope
unifyObjectScope :: Binding -> Term -> Value -> Maybe Binding
unifyObjectScope b _ (ValScope []) = pure b
unifyObjectScope b (TermLit (LitScope patternScope)) (ValScope (v : _)) = do
  guard $ v `elem` patternScope
  pure b
unifyObjectScope b (TermVar var) (ValScope scope@(v : _)) =
  case B.lookup var b of
    Nothing -> pure $ B.extend b var (ValScope scope)
    Just (ValScope x) -> guard (v `elem` x) >> pure b
    _ -> error "no"
unifyObjectScope _ _ _ = error "no"

unifyObjPattern :: Binding -> BasicTuple -> ObjectPattern -> Maybe Binding
unifyObjPattern b (BasicTuple pr (pval : vs)) (ElabObj sc p) = do
  b0 <- unifyObjectScope b sc pval
  b1 <- unifyPattern1 b0 (BasicTuple pr vs) p
  pure b1
unifyObjPattern _ _ _ = error "unelab"

unifyMomPattern :: Binding -> BasicTuple -> MomentPattern -> Maybe Binding
unifyMomPattern b (BasicTuple pr (pval : itval : ValInt stval : vs)) (ElabMom sc it st p) = do
  guard (stval == st)
  b0 <- unifyVal b sc pval -- todo
  b1 <- unifyVal b0 it itval
  b2 <- unifyPattern1 b1 (BasicTuple pr vs) p
  pure b2
unifyMomPattern _ _ _ = error "unelab"

selectMoments :: Binding -> Timestamp -> MomentPattern -> Db -> [Binding]
selectMoments b ts p = mapMaybe $ \DbEntry{timestamp, entryTuple} ->
  if timestamp > ts then unifyMomPattern b entryTuple p else Nothing

selectObjects :: Binding -> ObjectPattern -> Db -> [Binding]
selectObjects b p = mapMaybe $ \DbEntry{entryTuple} -> unifyObjPattern b entryTuple p

bjoins :: [Binding] -> [Binding] -> [Binding]
bjoins as bs = flip concatMap as (\a -> mapMaybe (B.join a) bs)

joins :: Foldable t => t BasicTuple -> [Pattern] -> [Binding]
joins db ps = foldl' bjoins [B.empty] (map (unifyPattern db) ps)

subTerm :: Binding -> Term -> Value
subTerm b (TermVar v) =
  case (B.lookup v b) of
    Nothing -> error $ "missing key: " <> v
    Just x -> x
subTerm _ (TermLit l) = valueOfLit l
subTerm _ _ = error "todo"

substitute :: Binding -> Pattern -> BasicTuple
substitute b (Pattern p ts) = BasicTuple p (map (subTerm b) ts)
