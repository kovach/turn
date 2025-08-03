module Main where

import Prelude hiding (Word, lex)
import Parse
import ParserCombinator

main = do
  putStrLn "example parses:"
  chk1
  putStrLn "example queries:"
  chk "cat saw X with Z"
  chk "cat saw X"
  chk "(friend X) on Y"

{-

# Notes

# Todo
  repl
  articles
-}

