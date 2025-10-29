{-# LANGUAGE PatternSynonyms, ScopedTypeVariables #-}
module Core where

import Data.List hiding (insert, delete)
import Data.Maybe
import Control.Monad
import Control.Monad.State

import Types
import Binding (Binding)
import qualified Binding as B

pattern MomentTuple pred it st vs =
  Tuple (Core pred (ValMoment (it, st) : vs)) (ValBool True)

pattern LocalTuple scope pred vs w <-
  Tuple (Core pred (ValEpisode scope : _ : vs)) w

tupleParent (LocalTuple s _ _ _) = s

data ScopedPattern = ScopedPattern
  { s_scope :: Term
  , s_id :: Term
  , s_stage :: Phase
  , s_pattern :: Pattern }
  deriving (Eq, Show)

data ObjectPattern = ObjectPattern
  { o_scope :: Maybe Term
  , o_pattern :: Pattern }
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

instance PP ScopedPattern where
  pp (ScopedPattern _ _ s p) = pp s <> pp p

instance PP Operation where
  pp (Query _ p) = pp p
  pp (Posit p) = pp p
  pp (Choose' t (Right ps)) = "?[" <> pp t <> "]" <> pwrap (unwords $ map pp ps)
  pp x = show x

instance PP Story where pp = intercalate ", " . map pp

instance PP StoryRec where
  pp (StoryRec b s) = pp b <> ": " <> pp s

class Db a where
  dbInsert :: DbEntry -> a -> a
  dbDelete :: Timestamp -> a -> (Tuple, a)
  dbSize :: a -> Int
  dbEntries :: a -> [DbEntry]
  dbQueryObjects :: a -> ScopedPattern -> Binding -> [Binding]

data DbEntry = DbEntry
  { timestamp  :: Timestamp
  , entryTuple :: Tuple }
  deriving (Show, Eq)

type DbEntries = [DbEntry]

data DbStateRec db = DbStateRec
  { counter :: Int
  , db :: db
  , stories :: [StoryRec] }
  deriving (Eq)

---------------------

isEmptyStory (StoryRec _ []) = True
isEmptyStory _ = False

blocksMoment :: StoryRec -> Timestamp -> Bool
blocksMoment StoryRec{storyContext} ts =
  B.refers ts storyContext

class Monad m => Counter m where
  takeCounter :: m Int

-- TODO
fresh :: MonadState (DbStateRec db) m => m Int
fresh = do
  v <- gets counter
  modify $ \s -> s { counter = v + 1 }
  pure v

freshVar :: MonadState (DbStateRec db) m => m Term
freshVar = do
  v <- fresh
  pure $ TermVar ("v" <> show v)

freshVar' :: MonadState (DbStateRec db) m => String -> m Term
freshVar' str = do
  v <- gets counter
  modify $ \s -> s { counter = v + 1 }
  pure $ TermVar ("_" <> str <> show v)

freshMomentId n = do
  v <- gets counter
  modify $ \s -> s { counter = v + 1 }
  pure $ n <> show v

instance PP DbEntry where
  pp DbEntry{timestamp, entryTuple} =
    show timestamp <> ":" <> pp entryTuple

-- Join stuff --
addScope :: Scope -> Core -> Core
addScope s (Core p vs) = Core p (ValEpisode s : vs)

addMoment :: Moment -> Core -> Core
addMoment mom (Core p vs) = Core p (ValMoment mom : vs)

-- tuple format:
-- predicate [ parentScope, ... values ]
insert :: (Db db, MonadState (DbStateRec db) m) => Core -> m ()
insert t = do
  i <- fresh
  modify $ \s -> s { db = dbInsert (DbEntry i (boolean $ t)) (db s) }

findContainer :: EpisodeType -> Episode -> Maybe Episode
findContainer _ [] = Nothing
findContainer ty e@((_, ty') : _) | ty == ty' = Just e
findContainer ty (_ : r) = findContainer ty r

insertMoment :: (Db db, MonadState (DbStateRec db) m) => Pred -> Phase -> Scope -> Core -> m Scope
insertMoment pr st context t = do
  let (parent, etype) =
        case pr of
          Pred p -> (context, p)
          ScopedPred ty p -> do
            case findContainer ty context of
              Just context' -> (context', p)
              Nothing -> error "bad scope"
          ExtPred {} -> error "cannot insert into external predicate (?)"
  name <- freshMomentId "e"
  let m = (name, etype) : parent
  let removeScope = \case
        Core (ScopedPred _ p) vs -> Core (Pred p) vs
        p -> p
  insert (addMoment (m, st) $ removeScope t)
  pure m

removeScopeMoment :: Tuple -> Tuple
removeScopeMoment (Tuple (Core p (_ : _ : vs)) w) = Tuple (Core p vs) w

phaseSucc :: Phase -> Phase
phaseSucc Pre  = Active
phaseSucc Active = Done
phaseSucc _ = error ""

insertSuccessor :: (Db db, MonadState (DbStateRec db) m) => Tuple -> m ()
insertSuccessor (MomentTuple pr it stval vs) = do
  i <- fresh
  modify $ \s -> s { db = dbInsert (DbEntry i (MomentTuple pr it (phaseSucc stval) vs)) (db s) }
insertSuccessor e = error $ show e

delete :: (Db db, MonadState (DbStateRec db) m) => Timestamp -> m Tuple
delete ts = do
  db0 <- gets db
  let (result, db1) = dbDelete ts db0
  modify $ \s -> s { db = db1 }
  pure result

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
evalFn "maxScope" vs =
  case maximumScope (map (\case ValEpisode s -> s) vs) of
    Just s -> ValEpisode s
    Nothing -> error $ show vs
evalFn x _ = error $ "undefined fn: " <> x

-- TODO names
subCore :: Binding -> CorePattern -> Core
subCore b (CorePattern p ts) = Core p (map (subTerm b) ts)

subPattern :: Binding -> Pattern -> Tuple
subPattern b (Pattern core w) = Tuple (subCore b core) (subTerm b w)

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
unifyVal subst (TermVar "_") _ = pure subst
unifyVal subst (TermVar var) v =
  case B.lookup var subst of
    Nothing -> Just (B.extend subst var v)
    Just v' -> if v' == v then Just subst else Nothing
unifyVal subst (TermLit l) v = if valueOfLit l == v then Just subst else Nothing
unifyVal _ t _ = error $ "invalid pattern: " <> show t

unifyCorePattern :: Binding -> CorePattern -> Core -> Maybe Binding
unifyCorePattern b (CorePattern p ts) (Core p' vs) = do
    guard $ p == p' && length vs == length ts
    foldM (\x (y, z) -> unifyVal x y z) b (zip ts vs)

type DepBinding = ([Tuple], Binding)

unifyCorePattern' :: DepBinding -> CorePattern -> Tuple -> Maybe DepBinding
unifyCorePattern' (deps, b) pat tup@(Tuple core _) = do
    b' <- unifyCorePattern b pat core
    pure (tup : deps, b')

unifyPattern :: DepBinding -> Pattern -> Tuple -> Maybe DepBinding
unifyPattern (deps, b0) (Pattern pat w) tup@(Tuple core wv) = do
    b1 <- unifyCorePattern b0 pat core
    b2 <- unifyVal b1 w wv
    pure (tup : deps, b2)

unifyObjPattern :: Binding -> DbEntry -> ScopedPattern -> Maybe Binding
unifyObjPattern b entry (ScopedPattern sc it st p) =
  case entry of
    (DbEntry ts (MomentTuple pr itval stval vs)) -> do
      let par = tail itval
      let pval = ValEpisode par
      guard (st == Fact || stval == st)
      b0 <- unifyMomentScope b sc pval -- todo
      b1 <- unifyVal b0 it (ValEpisode itval)
      b2 <- unifyCorePattern b1 p (Core pr vs)
      pure $ B.addDependency b2 ts
    _ -> Nothing
unifyObjPattern _ _ _ = error "unelab"

unifyMomPattern :: Binding -> DbEntry -> ScopedPattern -> Maybe Binding
unifyMomPattern b entry (ScopedPattern sc it st p) =
  case entry of
    (DbEntry _ (MomentTuple pr itval stval vs)) -> do
      let par = tail itval
      let pval = ValEpisode par
      guard (st == Fact || stval == st)
      b0 <- unifyMomentScope b sc pval -- todo
      b1 <- unifyVal b0 it (ValEpisode itval)
      b2 <- unifyCorePattern b1 p (Core pr vs)
      pure b2
      -- pure $ B.addDependency b2 ts
    _ -> Nothing
unifyMomPattern _ _ _ = error "unelab"

selectMoments :: Binding -> Timestamp -> ScopedPattern -> DbEntries -> [Binding]
selectMoments b ts p = mapMaybe $ \e ->
  if timestamp e > ts then do
    unifyMomPattern b e p
  else Nothing

selectObjects :: Binding -> ScopedPattern -> DbEntries -> [Binding]
selectObjects b p = mapMaybe $ \e -> unifyMomPattern b e p

stepOperation :: (Db db, MonadState (DbStateRec db) m) =>
  Binding -> Operation -> Story -> m [StoryRec]
stepOperation b p k =
  let continue bs = [StoryRec b' k | b' <- bs] in
  case p of
    Posit (ScopedPattern par (TermVar itVar) ph pat) -> do
      let ValEpisode parVal = subTerm b par
      name <- insertMoment (corePatternPred pat) ph parVal (subCore b pat)
      let b' = B.extend b itVar (ValEpisode name)
      pure (continue [b'])
    Posit e -> error $ "bad posit: " <> show e

    Query (EpisodeQuery ts) pat -> do
      current <- gets counter
      d <- gets (dbEntries . db)
      let bs = selectMoments b ts pat d
      pure $ StoryRec b (Query (EpisodeQuery current) pat : k) : continue bs
    Query ObjectQuery pat -> do
      db0 <- gets (db)
      let bs = dbQueryObjects db0 pat b
      pure (continue bs)

    Choose' _ (Right _) -> error "todo"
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

step :: (PP db, Db db, MonadState (DbStateRec db) m) => Command -> m Bool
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
    _ -> notDone -- incorrect

step (Assert numTuples) = do
  d <- gets db
  let n = dbSize d
  if (n /= numTuples) then error $ "expected " <> show numTuples <> " but saw " <> show n <> " in db:\n" <> pp d
                      else notDone

step (Advance ts) = do
  bt <- delete ts
  insertSuccessor bt
  notDone

step Exit = done
