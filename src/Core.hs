{-# LANGUAGE PatternSynonyms #-}

module Core where

import Data.Maybe
import Control.Monad
import Control.Monad.State
import System.IO
import System.Environment

import Types
import RelVar
import Binding (Binding)
import qualified Binding as B

data ScopedPattern = ScopedPattern
  { s_scope :: Term
  , s_id :: Term
  , s_stage :: Stage
  , s_pattern :: Pattern }
  deriving (Eq, Show)

-- todo move
data PositNestPattern = PositNestPattern
  { call_input :: [Pattern]
  , call_output :: [Pattern] }
  deriving (Eq, Show)

data QueryNestPattern = QueryNestPattern Story
  deriving (Eq, Show)

data Actor' = User Term (Either [Binding] [ScopedPattern]) -- todo story
  deriving (Eq, Show)

data SpecialOp
  = Await Term
  deriving (Eq, Show)

data Temporal = ObjectQuery | EpisodeQuery Timestamp
  deriving (Eq, Show)

data Operation
  = Posit ScopedPattern
  | Query Temporal ScopedPattern
  | Choose' Actor'
  deriving (Eq, Show)

type Story = [Operation]

data StoryRec = StoryRec
  { storyContext :: Binding,
    storyBody    :: Story }
  deriving (Show, Eq)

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

--stepOperation :: MonadState (DbStateRec Db) m => Binding -> Operation -> Story -> m [StoryRec]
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
   Choose' (User i (Right ps)) -> do
     d <- gets db
     let bs = solveQuery d ps
     pure [StoryRec b $ Choose' (User i (Left bs)) : k]
   -- noop?
   Choose' (User _ (Left _)) -> pure [StoryRec b (p:k)]

data Command
  = Step Int
  | Choose Int [Int]
  | Assert Int
  | Advance Timestamp
  | Exit
  deriving Show

