{-# LANGUAGE ScopedTypeVariables, FunctionalDependencies, OverloadedStrings #-}
module Main where

import System.IO
import System.Environment
import Prelude hiding (Word, lex)
import qualified Data.Map as M
import Data.Map (Map)
import Data.List
import Control.Monad
import GHC.Stack

import Types
import ParserCombinator
import qualified Parse as P
import qualified TurnParser as TP
import qualified TurnMain as TM
import Derive
import qualified DeriveTest as DT
import ParserCombinator

main :: HasCallStack => IO ()
--main = mapM_ print test2
--main = REPL.main1
--main = REPL.runTests
--main = P.testFromFile
--main = TM.main1
main = DT.testDistance >> TM.main1

