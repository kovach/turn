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
  loadCore stories''
  --liftIO $ mapM_ (\x -> ppStoryDef x >> putStrLn "") defs
  pure []
  --pure commands

loadCore stories = do
  let stories' = map (StoryRec B.empty) stories
  modify $ \s -> s { stories = stories' }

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
  -- _ <- evalStateT (loadFile f) emptyState
  evalStateT (main' f) emptyState
  pure ()

main' :: String -> StateT (DbStateRec Db) IO ()
main' f = do
    commands <- loadFile f
    exit <- foldM (\_ x -> do
      exit <- doCommand x
      handleTrivial
      pure exit) False commands
    if exit then printState >> liftIO (putStrLn "done.") else go
  where
    printState = do
      db <- gets db
      liftIO $ putStrLn $
        "db:\n" <> pp db
        -- <>"\nstories:\n" <> indentation <> unlines (map show stories)

    handleTrivial = do
      st1 <- gets stories
      case pickAny (isEmptyStory . snd) (enumerate st1) of
        (Just (i, _), _) -> do
          _ <- doLine (show i) -- todo
          handleTrivial
        _ -> pure ()

    go = do
      handleTrivial
      stories <- gets stories
      case stories of
        [] -> do
          printState
          liftIO $ putStrLn "done."
        _ -> do
          prompt
          liftIO $ putStr "> " >> hFlush stdout
          exit <- (liftIO getLine) >>= doLine
          if exit then pure () else go

    indentation = "  "

    prompt = do
      liftIO $ putStrLn "---"
      printState
      stories <- gets stories
      forM_ (enumerate stories) $ \(i,q) ->
        liftIO $ putStrLn $
          indentation <> show i <> "[" <> show (length $ storyBody q) <> "]: " <> show q

    doCommand p = do
      s0 <- get
      exit <- step p
      s <- get
      if (s0 == s) then (liftIO $ putStrLn "no change!") else pure ()
      pure exit

    doLine line = do
      case fullParse P.command line of
        Left e -> do
          liftIO $ putStrLn $ "command parse error: " <> e
          notDone
        Right p -> do
          s0 <- get
          exit <- step p
          s <- get
          if (s0 == s) then (liftIO $ putStrLn "no change!") else pure ()
          pure exit

    enumerate :: [a] -> [(Int, a)]
    enumerate = zip [1..]

    pickAny :: (a -> Bool) -> [a] -> (Maybe a, [a])
    pickAny _ [] = (Nothing, [])
    pickAny p (x : xs) | p x = (Just x, xs)
    pickAny p (x : xs) = let (r, xs') = pickAny p xs in (r, x : xs')


