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

data ScopedPattern = ScopedPattern
  { s_scope :: Term
  , s_id :: Term
  , s_stage :: Phase
  , s_pattern :: Pattern }
  deriving (Eq, Show)

-- todo move
data PositNestPattern = PositNestPattern
  { call_input :: [Pattern]
  , call_output :: [Pattern] }
  deriving (Eq, Show)

data QueryNestPattern = QueryNestPattern Story
  deriving (Eq, Show)

data SpecialOp
  = Await Term
  deriving (Eq, Show)

data Temporal = ObjectQuery | EpisodeQuery Timestamp
  deriving (Eq, Show)

data Operation
  = Posit ScopedPattern
  | Query Temporal ScopedPattern
  | Choose' Term (Either [Binding] [ScopedPattern])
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
addParentScope :: Scope -> BasicTuple -> BasicTuple
addParentScope s (BasicTuple p vs) = BasicTuple p (ValScope s : vs)

addScopeId :: Scope -> BasicTuple -> BasicTuple
addScopeId s (BasicTuple p vs) = BasicTuple p (ValScope s : vs)

addStage :: Stage -> BasicTuple -> BasicTuple
addStage s (BasicTuple p vs) = BasicTuple p (ValInt s : vs)

-- tuple format:
-- predicate [ parentScope, ... values ]
insert :: MonadState (DbStateRec Db) m => Scope -> BasicTuple -> m ()
insert sc t = do
  i <- fresh
  modify $ \s -> s { db = DbEntry i (addParentScope sc t) : db s }

insertMoment :: MonadState (DbStateRec Db) m => Stage -> Scope -> BasicTuple -> m Scope
insertMoment st parent t = do
  name <- freshMomentId "todo"
  let scopeId = name : parent
  insert parent (addScopeId scopeId $ addStage st $ t)
  pure scopeId

pattern MomentTuple pred par it stage vs = BasicTuple pred (ValScope par : ValScope it : ValInt stage : vs)

insertSuccessor :: MonadState (DbStateRec Db) m => BasicTuple -> m ()
insertSuccessor (MomentTuple pr pval it stval vs) = do
  i <- fresh
  modify $ \s -> s { db = DbEntry i (MomentTuple pr pval it (stval + 1) vs) : db s }
insertSuccessor _ = error ""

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
subTerm _ _ = error "todo"

substitute :: Binding -> Pattern -> BasicTuple
substitute b (Pattern p ts) = BasicTuple p (map (subTerm b) ts)

-- HERE: do relvar function
selectMoments = undefined
selectObjects = undefined
solveQuery = undefined

stepOperation :: MonadState (DbStateRec Db) m =>
  Binding -> Operation -> Story -> m [StoryRec]
stepOperation b p k = case p of
   Posit (ScopedPattern par (TermVar itVar) _ p) -> do
     let ValScope parVal = subTerm b par
     name <- insertMoment (0) parVal (substitute b p)
     let b' = B.extend b itVar (ValScope name)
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
   Choose' i (Right ps) -> do
     d <- gets db
     let bs = solveQuery d ps
     pure [StoryRec b $ Choose' i (Left bs) : k]
   -- noop?
   Choose' _ (Left _) -> pure [StoryRec b (p:k)]

data Command
  = Step Int
  | Choose Int [Int]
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

step (Choose rule choices) = do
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


