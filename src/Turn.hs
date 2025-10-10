module Turn where

import Data.Maybe
import Control.Monad
import Control.Monad.State
import System.IO
import System.Environment

import Types
import Binding (Binding)
import qualified Binding as B
import RelVar
import qualified Core as C

data TScopedPattern = TScopedPattern
  { m_scope :: Maybe Term
  , m_id :: Maybe Term
  , m_stage :: Phase
  , m_pattern :: Pattern }
  deriving (Eq, Show)

type Query = [Term]

data IOExpr = IOExpr [Query] [Query]
  deriving (Eq, Show)

data S
  = Query Query
  | SingleQuery TScopedPattern (Maybe Story)
  | Posit TScopedPattern (Maybe IOExpr)
  | Choose'' Term Story
  | Sub Story
  | Stop (Maybe Term)
  deriving (Eq, Show)

type Story = [S]

data Definition
  = StoryDef Story
  | SADDef String
  deriving (Eq, Show)
