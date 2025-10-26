{-# LANGUAGE ScopedTypeVariables, FunctionalDependencies, OverloadedStrings #-}
module Main where

import System.IO
import System.Environment
import Prelude hiding (Word, lex)
import qualified Data.Map as M
import Data.Map (Map)
import Data.List
import Control.Monad

import Types
import ParserCombinator
import qualified Parse as P
import qualified TurnParser as TP
import qualified TurnMain as TM
import Derive
import ParserCombinator

main :: IO ()
--main = mapM_ print test2
--main = REPL.main1
--main = REPL.runTests
--main = P.testFromFile
--main = TM.main1
main = testDistance >> TM.main1

testDistance = do
  hSetBuffering stdin NoBuffering
  let fn = "tests/a.rules"
  r <- TP.parseFile TP.rules fn
  let x = fixUp 10 (ofRules r)
  if not ((length $ toMomentTuples $ matches x) == 26) then error "failed" else putStrLn "sad unit test ok"

main' args = do
  hSetBuffering stdin NoBuffering
  let fn = case args of
            [_fn] -> _fn
            _ -> "tests/a.rules"
  r <- TP.parseFile TP.rules fn
  let x = fixUp 10 (ofRules r)
  if not ((length $ toMomentTuples $ matches x) == 26) then error "failed" else pure ()
  go [ofRules r]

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
