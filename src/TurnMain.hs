{-# LANGUAGE ScopedTypeVariables, FunctionalDependencies, OverloadedStrings #-}
module TurnMain where

import Control.Monad
import Control.Monad.State
import System.IO
import System.Environment

import Types
import qualified Binding as B
import Join
import ParserCombinator
import qualified TurnParser as P
import Core
import Turn

notComment s =
  case dropWhile (== ' ') s of
    '#' : _ -> False
    _ -> True

ppStory (StoryDef st) = do
  putStrLn "Story"
  mapM_ putStrLn $ map (\s -> "  " <> show s) st
ppStory (SADDef st) = putStrLn st

loadFile :: String -> StateT (DbStateRec Db) IO [Command]
loadFile f = do
  let withoutComment =
        unlines . filter notComment .
        takeWhile (/= "#exit") . lines $ f
  --let (stories, commands) = assertParse P.inputFile withoutComment
  let defs = assertParse (P.program <* ws) withoutComment
  --stories' <- mapM ((StoryRec [B.empty] <$>) . elabStory) stories
  --modify $ \s -> s { stories = stories' }
  liftIO $ mapM_ (\x -> ppStory x >> putStrLn "") defs
  pure []
  --pure commands

emptyState = DbStateRec
    { counter=0
    , db= []
    , stories= [] }

main1 :: IO ()
main1 = do
  a <- getArgs
  let fn = case a of
             [fn_] -> fn_
             _ ->  "tests/ttt.log"
  f <- readFile fn
  _ <- evalStateT (loadFile f) emptyState
  pure ()
