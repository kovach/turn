module DeriveTest where

import System.IO
import System.Environment
import Prelude hiding (Word, lex)
import qualified Data.Map as M
import Data.Map (Map)
import Data.List
import Control.Monad
import GHC.Stack
import Control.Monad.State

import Types
import ParserCombinator
import qualified Parse as P
import qualified TurnParser as TP
import Turn
import Derive
import LocalDerive

loadAndLocalize fn = do
  r0 <- TP.parseFile TP.rules fn
  r1 <- evalStateT (mapM localize r0) emptyState
  pure $ ofRules r1

testDistance = do
  let fn = "tests/a.rules"
  struct <- loadAndLocalize fn
  let x = fixUp 10 struct
  if not ((length $ toMomentTuples $ matches x) == 26) then error "failed" else putStrLn "sad unit test ok"

main = getArgs >>= main'

main' args = do
  hSetBuffering stdin NoBuffering
  let fn = case args of
            [_fn] -> _fn
            _ -> "tests/a.rules"
  struct <- loadAndLocalize fn
  go [struct]

go now@(s:history) = do
  ppp s
  c <- getChar
  case c of
    'j' -> putStrLn ": forward" >> go (step s:now)
    'k' -> putStrLn ": back" >> go (history)
    'q' -> putStrLn ": done"
    _   -> putStrLn ": same" >> go now
go [] = error "requires initial state"

ppp :: PP a => a -> IO ()
ppp = putStrLn . pp
