module Turn where

import Data.List ( find )

import Types
import Binding (Binding)
import qualified Binding as B
import qualified Core as C
import Core (DbEntry(..))
import Derive

data TScopedPattern = TScopedPattern
  { m_scope :: Maybe Term
  , m_id :: Maybe Term
  , m_stage :: Phase
  , m_pattern :: CorePattern }
  deriving (Eq, Show)

type Query = [Term]

data IOExpr = IOExpr [Query] [Query]
  deriving (Eq, Show)

data S
  = Query Query
  | SingleQuery TScopedPattern (Maybe Story)
  | Posit TScopedPattern (Maybe IOExpr)
  | Choose' Term Story
  | Sub Story
  | Stop (Maybe Term)
  deriving (Eq, Show)

type Story = [S]

data Definition
  = StoryDef Story
  | SADDef String
  deriving (Eq, Show)

data TheDb = TheDb
  { entries :: [DbEntry]
  , derivations :: Struct
  }
  deriving (Eq)

instance PP TheDb where
  -- TODO
  pp = unlines . map pp . entries


dbAddTuple :: DbEntry -> TheDb -> TheDb
dbAddTuple e d = d { entries = e : entries d }

dbDelete :: Timestamp -> TheDb -> (Tuple, TheDb)
dbDelete ts db@TheDb{ entries } =
  let Just entry = find (\t -> timestamp t == ts) entries
  in (entryTuple entry, db { entries = filter (\t -> timestamp t /= ts) entries })

instance C.Db TheDb where
  dbInsert = dbAddTuple
  dbDelete = dbDelete
  dbSize = length . entries
  dbEntries = entries
