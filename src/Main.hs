module Main where

import Prelude hiding (Word, lex)
import REPL
import EpisodeParser
import ParserCombinator
import E

-- main = do
--   putStrLn "example parses:"
--   chk1
--   putStrLn "example queries:"
--   chk "cat saw X with Z"
--   chk "cat saw X"
--   chk "(friend X) on Y"

--main = mapM_ print test2
main = REPL.runTests
--main = REPL.main1
