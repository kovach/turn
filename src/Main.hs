module Main where

import qualified Data.Map as M
import Data.Map (Map)

import Prelude hiding (Word, lex)
import ParserCombinator
import Parse as P
import TurnParser
import qualified TurnMain as TM
import Derive

--b1 = square 20 # lwG 0.05

-- main = do
--   putStrLn "example parses:"
--   chk1
--   putStrLn "example queries:"
--   chk "cat saw X with Z"
--   chk "cat saw X"
--   chk "(friend X) on Y"

main :: IO ()
--main = mapM_ print test2
--main = REPL.main1
--main = REPL.runTests
--main = P.testFromFile
main = TM.main1
