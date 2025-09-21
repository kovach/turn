{-# LANGUAGE PatternSynonyms #-}
module Episode where

import Control.Monad.State

import Types
import Binding (Binding)
import qualified Binding as B

data Command
  = Step Int
  | Choose Int [Int]
  | Assert Int
  | Advance Timestamp
  | Exit
  deriving Show

data Pattern = Pattern Pred [Term]
  deriving (Show, Eq, Ord)

data Direction = Up | Down | Immediate
  deriving (Eq, Show)
data ObjectPattern = ObjectPattern
  { obj_scope :: Maybe Term
  , obj_pattern :: Pattern }
  deriving (Eq, Show)

data MomentPattern = MomentPattern
  { mom_scope :: Maybe Term
  , mom_id :: Maybe Term
  , mom_stage :: Stage
  , mom_pattern :: Pattern }
  deriving (Eq, Show)

pattern ElabObj sc p = ObjectPattern (Just sc) p
pattern ElabMom sc it st p = MomentPattern (Just sc) (Just it) st p

data PositNestPattern = PositNestPattern
  { call_input :: [Pattern]
  , call_output :: [Pattern] }
  deriving (Eq, Show)

data QueryNestPattern = QueryNestPattern Story
  deriving (Eq, Show)

data Position
  = PositMoment MomentPattern (Maybe PositNestPattern)
  | PositObject ObjectPattern
  deriving (Eq, Show)

pattern ElabPosertObj sc p ts = PositObject (ObjectPattern (Just sc) (Pattern p ts))
pattern ElabPosertMom sc it st p ts = PositMoment (MomentPattern (Just sc) (Just it) st (Pattern p ts)) Nothing

data Actor
  = User Term (Either [Binding] [ObjectPattern]) -- todo story
  | QueryObjects ObjectPattern
  | QueryMoments Timestamp MomentPattern (Maybe QueryNestPattern)
  deriving (Eq, Show)

data SpecialOp
  = Await Term
  deriving (Eq, Show)

data Operation
  = Posit Position
  | Query Actor
  | Special SpecialOp
  deriving (Eq, Show)

type Story = [Operation]
data StoryRec = StoryRec
  { storyContext :: [Binding],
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
  , stories :: [StoryRec]
  }
  deriving (Eq)

---------------------

blocksMoment :: StoryRec -> Timestamp -> Bool
blocksMoment StoryRec{storyContext} ts =
  any (B.refers ts) storyContext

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
