module RelVar where

import Data.Maybe
import Control.Monad
import Control.Monad.State
import System.IO
import System.Environment

import Types
import Binding (Binding)
import qualified Binding as B

data RV
  -- scope root it args
  = Obj Term Pred Pred [Term]
  -- scope phase it args
  | Epi Term Phase Pred [Term]
  | Join RV RV
  -- actor options
  | Choose Sym RV
  deriving (Show, Eq, Ord)

