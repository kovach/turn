{-# LANGUAGE PatternSynonyms #-}
module Core where

import Data.Maybe
import Control.Monad
import Control.Monad.State
import System.IO
import System.Environment
import Data.List ( find )

import Types
import Binding (Binding)
import qualified Binding as B

pattern MomentTuple pred par it st vs = BasicTuple pred (ValEpisode par : ValMoment it st : vs)
pattern BasicPattern p vs <- BasicTuple p (_ : _ : vs)

data ScopedPattern = ScopedPattern
  { s_scope :: Term
  , s_id :: Term
  , s_stage :: Phase
  , s_pattern :: Pattern }
  deriving (Eq, Show)

data Temporal = ObjectQuery | EpisodeQuery Timestamp
  deriving (Eq, Show)

data Operation
  = Posit ScopedPattern
  | Query Temporal ScopedPattern
  | Choose' Term (Either [Binding] [ScopedPattern])
  | Noop
  deriving (Eq, Show)

type Story = [Operation]

data StoryRec = StoryRec
  { storyContext :: Binding,
    storyBody    :: Story }
  deriving (Show, Eq)

isEmptyStory (StoryRec _ []) = True
isEmptyStory _ = False

data DbEntry = DbEntry
  { timestamp  :: Timestamp
  , entryTuple :: BasicTuple }
  deriving (Show, Eq)

type Db = [DbEntry]

data DbStateRec db = DbStateRec
  { counter :: Int
  , db :: db
  , stories :: [StoryRec] }
  deriving (Eq)

---------------------

blocksMoment :: StoryRec -> Timestamp -> Bool
blocksMoment StoryRec{storyContext} ts =
  B.refers ts storyContext

fresh :: MonadState (DbStateRec db) m => m Int
fresh = do
  v <- gets counter
  modify $ \s -> s { counter = v + 1 }
  pure v

freshVar :: MonadState (DbStateRec db) m => m Term
freshVar = do
  v <- gets counter
  modify $ \s -> s { counter = v + 1 }
  pure $ TermVar (show v)

freshVar' :: MonadState (DbStateRec db) m => String -> m Term
freshVar' s = do
  v <- gets counter
  modify $ \s -> s { counter = v + 1 }
  pure $ TermVar ("_" <> s <> show v)

freshMomentId n = do
  v <- gets counter
  modify $ \s -> s { counter = v + 1 }
  pure $ n <> show v

instance PP Db where
  pp = unlines . map pp
instance PP DbEntry where
  pp DbEntry{timestamp, entryTuple} =
    show timestamp <> ":" <> pp entryTuple

-- Join stuff --
addScope :: Scope -> BasicTuple -> BasicTuple
addScope s (BasicTuple p vs) = BasicTuple p (ValEpisode s : vs)

addMoment :: Moment -> BasicTuple -> BasicTuple
addMoment (ep,ph) (BasicTuple p vs) = BasicTuple p (ValMoment ep ph : vs)

-- tuple format:
-- predicate [ parentScope, ... values ]
insert :: MonadState (DbStateRec Db) m => Scope -> BasicTuple -> m ()
insert sc t = do
  i <- fresh
  modify $ \s -> s { db = DbEntry i (addScope sc t) : db s }

insertMoment :: MonadState (DbStateRec Db) m => Phase -> Scope -> BasicTuple -> m Scope
insertMoment st parent t = do
  name <- freshMomentId "e"
  let scopeId = name : parent
  insert parent (addMoment (scopeId, st) $ t)
  pure scopeId

phaseSucc :: Phase -> Phase
phaseSucc Pre  = Active
phaseSucc Active = Done
phaseSucc _ = error ""

insertSuccessor :: MonadState (DbStateRec Db) m => BasicTuple -> m ()
insertSuccessor (MomentTuple pr pval it stval vs) = do
  i <- fresh
  modify $ \s -> s { db = DbEntry i (MomentTuple pr pval it (phaseSucc stval) vs) : db s }
insertSuccessor e = error $ show e

delete :: MonadState (DbStateRec Db) m => Timestamp -> m BasicTuple
delete ts = do
  d <- gets db
  let Just t = find (\t -> timestamp t == ts) d
  modify $ \dbs -> dbs { db = filter (\t -> timestamp t /= ts) d }
  pure (entryTuple t)

subTerm :: Binding -> Term -> Value
subTerm b (TermVar v) =
  case (B.lookup v b) of
    Nothing -> error $ "missing key: " <> v
    Just x -> x
subTerm _ (TermLit l) = valueOfLit l
subTerm b (TermFn f args) =
  evalFn f $ map (subTerm b) args
subTerm _ _ = error "todo"

evalFn "add" [a,b] = a <> b
evalFn "mul" [a,b] = a `valMul` b
evalFn x _ = error $ "undefined fn: " <> x

substitute :: Binding -> Pattern -> BasicTuple
substitute b (Pattern p ts) = BasicTuple p (map (subTerm b) ts)

-- succeeds if term scope is a prefix of value scope
unifyMomentScope :: Binding -> Term -> Value -> Maybe Binding
unifyMomentScope b (TermLit (LitScope [])) _ = pure b
unifyMomentScope b (TermLit (LitScope (v : _))) (ValEpisode vs) = do
  guard (v `elem` vs)
  pure b
-- TODO!
unifyMomentScope  b (TermVar var) (ValEpisode vs) =
  case B.lookup var b of
    Just (ValEpisode (v : _)) -> guard (v `elem` vs) >> pure b
    Nothing -> pure $ B.extend b var (ValEpisode vs)
    _ -> error "no"
unifyMomentScope _ _ _ = error "no"

unifyVal :: Binding -> Term -> Value -> Maybe Binding
unifyVal subst (TermVar var) v =
  case B.lookup var subst of
    Nothing -> Just (B.extend subst var v)
    Just v' -> if v' == v then Just subst else Nothing
unifyVal subst (TermLit l) v = if valueOfLit l == v then Just subst else Nothing
unifyVal _ t _ = error $ "invalid pattern" <> show t

unifyPattern :: Binding -> Pattern -> BasicTuple -> Maybe Binding
unifyPattern b (Pattern p ts) (BasicTuple p' vs) = do
    guard $ p == p' && length vs == length ts
    foldM (\x (y, z) -> unifyVal x y z) b (zip ts vs)

type DepBinding = ([BasicTuple], Binding)

unifyPattern' :: DepBinding -> Pattern -> BasicTuple -> Maybe DepBinding
unifyPattern' (deps, b) (Pattern p ts) tup@(BasicTuple p' vs) = do
    guard $ p == p' && length vs == length ts
    b' <- foldM (\x (y, z) -> unifyVal x y z) b (zip ts vs)
    pure (tup : deps, b')

--todo
--unifyMoment :: Binding -> Term -> Value -> Maybe Binding
--unifyMoment subst = _

unifyMomPattern :: Binding -> DbEntry -> ScopedPattern -> Maybe Binding
unifyMomPattern b entry (ScopedPattern sc it st p) =
  case entry of
    (DbEntry ts (BasicTuple pr (pval : (ValMoment itval stval) : vs))) -> do
      guard (st == Fact || stval == st)
      b0 <- unifyMomentScope b sc pval -- todo
      b1 <- unifyVal b0 it (ValEpisode itval)
      b2 <- unifyPattern b1 p (BasicTuple pr vs)
      pure $ B.addDependency b2 ts
    _ -> Nothing
unifyMomPattern _ _ _ = error "unelab"

selectMoments :: Binding -> Timestamp -> ScopedPattern -> Db -> [Binding]
selectMoments b ts p = mapMaybe $ \e ->
  if timestamp e > ts then do
    unifyMomPattern b e p
  else Nothing

selectObjects :: Binding -> ScopedPattern -> Db -> [Binding]
selectObjects b p = mapMaybe $ \e -> unifyMomPattern b e p

stepOperation :: MonadState (DbStateRec Db) m =>
  Binding -> Operation -> Story -> m [StoryRec]
stepOperation b p k = case p of
   Posit (ScopedPattern par (TermVar itVar) ph p) -> do
     let ValEpisode parVal = subTerm b par
     name <- insertMoment ph parVal (substitute b p)
     let b' = B.extend b itVar (ValEpisode name)
     pure [StoryRec b' k]
   Posit e -> error $ "bad posit: " <> show e
   Query (EpisodeQuery ts) pat -> do
     current <- gets counter
     d <- gets db
     let bs = selectMoments b ts pat d
     pure $
       StoryRec b (Query (EpisodeQuery current) pat : k) :
       [StoryRec b' k | b' <- bs]
   Query ObjectQuery pat -> do
     d <- gets db
     let bs = selectObjects b pat d
     pure $ [StoryRec b' k | b' <- bs]
   --Choose' i (Right ps) -> do
   --  d <- gets db
   --  let bs = solveQuery d ps
   --  pure [StoryRec b $ Choose' i (Left bs) : k]
   -- noop?
   Choose' _ (Left _) -> pure [StoryRec b (p:k)]
   Noop -> pure $ [StoryRec b k]

data Command
  = Step Int
  | Choose Int [Binding]
  | Choose_ Int [Int]
  | Assert Int
  | Advance Timestamp
  | Exit
  deriving Show

modStories f = modify $ \s -> s { stories = f (stories s) }
putStories s = modStories (\_ -> s)

notDone :: Monad m => m Bool
notDone = pure False
done :: Monad m => m Bool
done = pure True

bjoins :: [Binding] -> [Binding] -> [Binding]
bjoins as bs = flip concatMap as (\a -> mapMaybe (B.join a) bs)

step :: MonadState (DbStateRec Db) m => Command -> m Bool
step (Step n) = do
  stories <- gets stories
  case splitAt (n-1) stories of
    (_, []) -> notDone
    (pre, StoryRec _ [] : rest) -> putStories (pre <> rest) >> notDone
    (pre, StoryRec bs (o : os) : rest) -> do
      srs <- stepOperation bs o os
      putStories (pre <> srs <> rest)
      notDone

step (Choose_ rule choices) = do
  stories <- gets stories
  case splitAt (rule-1) stories of
    (_, []) -> notDone
    (pre, StoryRec _ (o : os) : rest) ->
      case o of
        Choose' _ (Left cs) -> do
          let bs' = map (\i -> cs !! (i-1)) choices
          putStories (pre <> [StoryRec b' os | b' <- bs'] <> rest)
          notDone
        _ -> error "todo"
    _ -> notDone -- incorrect

step (Choose rule bindings) = do
  stories <- gets stories
  case splitAt (rule - 1) stories of
    (_, []) -> notDone
    (pre, StoryRec b (o : os) : rest) ->
      case o of
        -- ...danger
        _ -> do
          putStories (pre <> [StoryRec b' os | b' <- bjoins [b] bindings] <> rest)
          notDone
        _ -> error "todo"
    _ -> notDone -- incorrect


step (Assert numTuples) = do
  d <- gets db
  let n = length d
  if (n /= numTuples) then error $ "expected " <> show numTuples <> " but saw " <> show n <> " in db:\n" <> unlines (map show d)
                      else notDone

step (Advance ts) = do
  bt <- delete ts
  insertSuccessor bt
  notDone

step Exit = done


