{-# LANGUAGE ScopedTypeVariables, FunctionalDependencies, OverloadedStrings #-}
module Main where

import System.IO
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

--b1 = square 20 # lwG 0.05

-- main = do
--   putStrLn "example parses:"
--   chk1
--   putStrLn "example queries:"
--   chk "cat saw X with Z"
--   chk "cat saw X"
--   chk "(friend X) on Y"

--chk = print a
--  where
--    t = BasicTuple "foo" [1]
--    rules = assertParse TP.rule "foo V -- bar V"
--    s = emptyStruct { rules = [("r1", rules)] }
--    a = handleTupleMod s t True

main :: IO ()
--main = mapM_ print test2
--main = REPL.main1
--main = REPL.runTests
--main = P.testFromFile
--main = TM.main1
main = do
  hSetBuffering stdin NoBuffering
  r <- TP.parseFile TP.rules "tests/a.rules"
  let s = initRules $ ofRules r
  --let s1 = addAtom (BasicTuple "p" [1]) s
  go [s]

go [] = pure ()
go now@(s:history) = do
  ppp s
  c <- getChar
  case c of
    'j' -> go (step s:now)
    'k' -> go (history)
    _ -> go now

chk = do
  r <- TP.parseFile TP.rules "tests/a.rules"
  let s = ofRules r
  let s1 = addAtom (BasicTuple "p" [1]) s
  let s2 = step s1
  ppp s1
  print "--"
  ppp s2
  pure s2

