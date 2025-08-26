module Episode where

import Types

data Command
  = Step Int
  | Choose Int [Int]
  | Assert Int

data Assertion
  = Moment { scope :: Term, momentId :: Var, pattern :: Pattern }
  | Object { scope :: Term, pattern :: Pattern }
  deriving (Eq, Show)

data Actor
  = User Id (Either [Binding] Pattern) -- todo story
  | QueryObjects Pattern
  | QueryMoments Timestamp Pattern
  deriving (Eq, Show)

data Operation
  = Posit Assertion
  | Query Actor
  deriving (Eq, Show)

data Story = Story
  { storyContext :: [Binding],
    storyBody :: [Operation] }
  deriving (Show, Eq)

data DbEntry = DbEntry
  { timestamp :: Timestamp
  , entryParent :: Scope
  , entryTuple :: BasicTuple }
  deriving (Show, Eq)

type Db = [DbEntry]

data DbStateRec db = DbStateRec
  { counter :: Int
  , db :: db
  , stories :: [Story]
  }
  deriving (Eq)

