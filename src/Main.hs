{-# LANGUAGE ScopedTypeVariables, FunctionalDependencies, OverloadedStrings #-}
module Main where

import System.IO
import System.Environment
import Prelude hiding (Word, lex)
import qualified Data.Map as M
import Data.Map (Map)

import Types
import ParserCombinator
import qualified Parse as P
import qualified TurnParser as TP
import qualified TurnMain as TM
import Derive2
import ParserCombinator

main :: IO ()
--main = mapM_ print test2
--main = REPL.main1
--main = REPL.runTests
--main = P.testFromFile
--main = TM.main1
main = getArgs >>= main'

main' args = do
  hSetBuffering stdin NoBuffering
  let fn = case args of
            [_fn] -> _fn
            _ -> "tests/a.rules"
  r <- TP.parseFile TP.rules fn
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
