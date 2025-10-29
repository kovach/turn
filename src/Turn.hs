module Turn where

import Data.List
import Data.Maybe
import Data.Function ((&))
import Control.Monad.State

import Types
import Binding (Binding)
import qualified Binding as B
import Core (DbEntry(..))
import qualified Core as C
import Derive

data MomentPattern = MomentPattern
  { s_scope :: Maybe Term
  , s_id :: Maybe Term
  , s_stage :: Phase
  , s_pattern :: CorePattern }
  deriving (Eq, Show)

data ObjectPattern = ObjectPattern
  { o_scope :: Maybe Term
  , o_pattern :: Pattern }
  deriving (Eq, Show)

type Query = [Term]

data IOExpr = IOExpr [Query] [Query]
  deriving (Eq, Show)

data S
  = Query Query -- parsed into a series of object patterns
  | MomentQuery MomentPattern (Maybe Story)
  | ObjectQuery ObjectPattern
  | Posit MomentPattern (Maybe IOExpr)
  | Choose' Term Story
  | Sub Story
  | Stop (Maybe Term)
  deriving (Eq, Show)

instance PP MomentPattern where
  pp (MomentPattern _ _ s p) = pp s <> pp p

instance PP IOExpr where
  pp =
    let ppQs = intercalate ", " . map pp
    in \case
         IOExpr l [] -> ppQs l
         IOExpr l r -> ppQs l <> " -> " <> ppQs r

instance PP ObjectPattern where
  pp (ObjectPattern _ p) = pp p

instance PP S where
  pp (Query q) = concatMap pp q
  pp (MomentQuery p Nothing) = pp p
  pp (ObjectQuery p) = pp p
  pp (Posit (MomentPattern _ _ _ p) Nothing) = "+" <> pp p
  pp (Posit (MomentPattern _ _ _ p) (Just b)) = pp p <> "{" ++ pp b ++ "}"
  pp (Choose' t s) = "?[" <> pp t <> "]" <> pwrap (pp s)
  -- pp x = show x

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

-- TODO
instance Monad m => C.Counter ((StateT (C.DbStateRec TheDb) m)) where
  takeCounter = do
    v <- gets C.counter
    modify $ \s -> s { C.counter = v + 1 }
    pure v

emptyState = C.DbStateRec
    { counter =0
    , db = TheDb [] emptyStruct
    , stories = [] }

dbAddTuple :: DbEntry -> TheDb -> TheDb
dbAddTuple e d = d
  { entries = e : entries d
  -- TODO: provenance info?
  , derivations = fixUp 10 $ addAtom (entryTuple e) (derivations d) }

-- TODO: update derivations (not necessary?)
dbDelete :: Timestamp -> TheDb -> (Tuple, TheDb)
dbDelete ts db@TheDb{ entries } =
  let Just entry = find (\t -> timestamp t == ts) entries
  in (entryTuple entry, db { entries = filter (\t -> timestamp t /= ts) entries })

nearestRelation :: TheDb -> ObjectPattern -> Binding -> [Binding]
nearestRelation db (ObjectPattern scope pat) = undefined

instance C.Db TheDb where
  dbInsert = dbAddTuple
  dbDelete = dbDelete
  dbSize = length . toMomentTuples . matches . derivations
  dbEntries = entries
  dbQueryObjects db p b = mapMaybe (\e -> C.unifyMomPattern b e p) ts
    where
      ts = (db & derivations & matches & toMomentTuples & map (DbEntry fakeTimestamp))
      -- need to compute nearest enclosing non-empty
