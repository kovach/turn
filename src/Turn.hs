module Turn where

import Data.List
import Data.Maybe
import Data.Function ((&))

import Types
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

instance PP TScopedPattern where
  pp (TScopedPattern _ _ s p) = pp s <> pp p

instance PP IOExpr where
  pp =
    let ppQs = intercalate ", " . map pp
    in \case
         IOExpr l [] -> ppQs l
         IOExpr l r -> ppQs l <> " -> " <> ppQs r

instance PP S where
  pp (Query q) = concatMap pp q
  pp (SingleQuery p Nothing) = pp p
  pp (Posit (TScopedPattern _ _ _ p) Nothing) = "+" <> pp p
  pp (Posit (TScopedPattern _ _ _ p) (Just b)) = pp p <> "{" ++ pp b ++ "}"
  pp (Choose' t s) = "?[" <> pp t <> "]" <> pwrap (pp s)
  pp x = show x

instance PP Story where pp = intercalate ", " . map pp

type Story = [S]

data Definition
  = StoryDef Story
  | SADDef [Rule]
  deriving (Eq, Show)

data TheDb = TheDb
  { entries :: [DbEntry]
  , derivations :: Struct
  }
  deriving (Eq)

instance PP TheDb where
  pp d =
    let a = unlines . map pp . entries $ d
        b = pp (derivations d)
    in a <> "\n" <> b

dbAddTuple :: DbEntry -> TheDb -> TheDb
dbAddTuple e d = d
  { entries = e : entries d
  -- TODO: provenance info?
  , derivations = fixUp 10 $ addAtom (C.removeScopeMoment $ entryTuple e) (derivations d) }

-- TODO: update derivations (not necessary?)
dbDelete :: Timestamp -> TheDb -> (Tuple, TheDb)
dbDelete ts db@TheDb{ entries } =
  let Just entry = find (\t -> timestamp t == ts) entries
  in (entryTuple entry, db { entries = filter (\t -> timestamp t /= ts) entries })

instance C.Db TheDb where
  dbInsert = dbAddTuple
  dbDelete = dbDelete
  dbSize = length . entries
  dbEntries = entries
  dbQueryObjects db p b = mapMaybe (\e -> C.unifyMomPattern b e p) ts
    where
      ts = entries db <> (db & derivations & matches & toMomentTuples & map (DbEntry fakeTimestamp))
