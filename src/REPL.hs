{-# LANGUAGE OverloadedStrings #-}
module REPL where

import Control.Monad
import Data.IORef
import Control.Exception
import System.IO

import Types
import Join

import ParserCombinator

fileName = "test.log"

data BadInput = BadInput
  deriving Show
instance Exception BadInput

data Command
  = Step Int
  | Choose Int [Int]

parseCommand  :: String -> Either Error Command
parseCommand str = fst <$> unParser p str
  where
    p :: Parser Command
    p = ((Step <$> nat)) <|> ((string "c") *> (Choose <$> (ws1 *> nat ) <*> (many (ws1 *> nat))))

data Actor
  = User Id (Either [Binding] Pattern)
  | ActorObject Pattern
  | ActorMoment Pattern
  deriving Show

data Operation
  = Insert Pattern
  | Query Actor
  deriving Show
data Story = Story [Binding] [Operation]
  deriving Show
data St = St { db :: DB, stories :: [Story] }
  deriving Show

initialState :: St
initialState = St {db=[], stories=[]}

isEmptyStory (Story _ []) = True
isEmptyStory _ = False

step :: Command -> St -> St
step (Step n) st@St {db, stories} =
  case splitAt (n-1) stories of
    (_, []) -> st
    (pre, Story _ [] : rest) -> St {db, stories= pre <> rest}
    (pre, Story bs (o : os) : rest) ->
      case o of
        Insert p ->
          let db' = foldr (\b acc -> substitute b p : acc) db bs in
          St {db= db', stories= pre <> [Story bs os] <> rest}
        Query (ActorObject p) ->
          let bs' = bjoins bs (unifyPattern db p)
          in St {db, stories= pre <> [Story bs' os] <> rest}
        Query (User i (Right p)) ->
          let bs' = bjoins bs (unifyPattern db p)
          in St {db, stories= pre <> [Story bs $ Query (User i (Left bs')) : os] <> rest}
        _ -> throw BadInput
step (Choose rule choices) st@St {db, stories} =
  case splitAt (rule-1) stories of
    (_, []) -> st
    (pre, Story _ (o : os) : rest) ->
      case o of
        Query (User _ (Left cs)) ->
          let bs' = map (\i -> cs !! (i-1)) choices
          in St {db, stories= pre <> [Story bs' os] <> rest}
        _ -> error "todo"
    _ -> error "invalid story selection"

enumerate :: [a] -> [(Int, a)]
enumerate = zip [1..]

pickAny :: (a -> Bool) -> [a] -> (Maybe a, [a])
pickAny _ [] = (Nothing, [])
pickAny p (x : xs) | p x = (Just x, xs)
pickAny p (x : xs) = let (r, xs') = pickAny p xs in (r, x : xs')

mkStory s = Story [emptyBinding] s

chooseP = mkStory
  [ Query $ User "" $ Right $ Pattern "p" [TermVar "X", TermVar "Y"]
  , Insert $ Pattern "choice" [TermVar "X", TermVar "Y"] ]

i p ts = Insert (Pattern (Pred p) ts)

main = do
    f <- readFile fileName
    ref :: IORef St <- newIORef (St {db=[], stories= [
      mkStory
        [ i "p" ["a", "b"]
        , Insert $ Pattern (Pred "p") ["b", "a"]
        ],
      chooseP,
      mkStory [
        Query $ ActorObject $ Pattern "p" [TermVar "X", TermVar "Y"],
        Insert $ Pattern "q" [TermVar "X", TermVar "Y"]
      ]]})

    forM_ (lines f) (\x -> doLine ref x >> handleTrivial ref)

    handle (\case { UserInterrupt -> putStrLn "done."; e -> throwIO e }) $
      go ref

  where
    printState ref = do
      St {db} <- readIORef ref
      putStrLn $
        "db: " <> show db
        -- <>"\nstories:\n" <> indentation <> unlines (map show stories)

    handleTrivial ref = do
      St {stories} <- readIORef ref
      case pickAny (isEmptyStory . snd) (enumerate stories) of
        (Just (i, _), _) -> do
          doLine ref (show i) -- todo
          handleTrivial ref
        _ -> pure ()

    go ref = do
      handleTrivial ref
      St {stories} <- readIORef ref
      case stories of
        [] -> printState ref >> putStrLn "done."
        _ -> do
          prompt ref
          putStr "> " >> hFlush stdout
          getLine >>= doLine ref
          go ref

    indentation = "  "

    prompt ref = do
      putStrLn "---"
      printState ref
      St {stories} <- readIORef ref
      forM_ (enumerate stories) $ \(i,q) ->
        putStrLn $
          indentation <> show i <> ": " <> show q

    doLine ref line = do
      case parseCommand line of
        Left e -> putStrLn $ "error: " <> e
        Right p -> catch (modifyIORef' ref (step p))
          (\case { BadInput -> putStrLn $ "bad choice"})


{-
-}
