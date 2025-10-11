{-# LANGUAGE ScopedTypeVariables, FunctionalDependencies, OverloadedStrings #-}
module TurnMain where

import Control.Monad
import Control.Monad.State
import System.IO
import System.Environment
import Data.List
import Data.Maybe

import Types
import qualified Binding as B
import Join
import ParserCombinator
import qualified TurnParser as P
import Core
import Turn
import TurnElab

notComment s =
  case dropWhile (== ' ') s of
    '#' : _ -> False
    _ -> True

removeLineComment = takeWhile (/= '#')

ppStory (st) = do
  putStrLn "Story"
  mapM_ putStrLn $ map (\s -> "  " <> show s) st
ppStoryDef (StoryDef st) = do
  putStrLn "Story"
  mapM_ putStrLn $ map (\s -> "  " <> show s) st
ppStoryDef (SADDef st) = putStrLn st

toStory (StoryDef s) = Just s
toStory _ = Nothing

loadFile :: String -> StateT (DbStateRec Db) IO [Command]
loadFile f = do
  let withoutComment =
        unlines . map removeLineComment . filter notComment .
        takeWhile (/= "#exit") . lines $ f
  --let (stories, commands) = assertParse P.inputFile withoutComment
  let defs = assertParse (P.program <* ws) withoutComment
  let (stories) = mapMaybe (toStory) defs
  stories' <- mapM (flattenStory rootScopeTerm) stories
  stories'' <- mapM convert stories'
  --stories' <- mapM ((StoryRec [B.empty] <$>) . elabStory) stories
  --modify $ \s -> s { stories = stories' }
  liftIO $ mapM_ ppStory stories'
  liftIO $ print "OKOK"
  liftIO $ mapM_ print stories''
  --liftIO $ mapM_ (\x -> ppStoryDef x >> putStrLn "") defs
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
  putStrLn $ "reading file: " <> fn
  f <- readFile fn
  _ <- evalStateT (loadFile f) emptyState
  pure ()
