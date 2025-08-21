{-# LANGUAGE FunctionalDependencies, OverloadedStrings #-}
module REPL where

import Control.Monad
import Control.Monad.State
import Data.IORef
import Control.Exception
import System.IO
import Control.Monad.State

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

type Db = [(Timestamp, BasicTuple)]

data DbStateRec db = DbStateRec
  { counter :: Int
  , db :: db
  , stories :: [Story]
  }

emptyDbRec :: DbStateRec Db
emptyDbRec = DbStateRec 0 [] []

--instance Monad m => DbState (StateT (DbStateRec Db) m) Db where
fresh :: MonadState (DbStateRec db) m => m Int
fresh = do
  v <- gets counter
  modify $ \s -> s { counter = v + 1 }
  pure v
insert :: MonadState (DbStateRec Db) m => BasicTuple -> m ()
insert t = do
  i <- fresh
  modify $ \s -> s { db = (i, t) : db s }

isEmptyStory (Story _ []) = True
isEmptyStory _ = False

modStories f = modify $ \s -> s { stories = f (stories s) }

step :: MonadState (DbStateRec Db) m => Command -> m ()
step (Step n) = do
  stories <- gets stories
  case splitAt (n-1) stories of
    (_, []) -> pure ()
    (pre, Story _ [] : rest) -> modStories $ \_ -> pre <> rest
    (pre, Story bs (o : os) : rest) ->
      case o of
        Insert p -> do
          --let db' = foldr (\b acc -> substitute b p : acc) db bs in
          forM_ bs (\b -> insert (substitute b p))
          modStories $ \_ -> pre <> [Story bs os] <> rest
        Query (ActorObject p) -> do
          d <- gets (map snd . db) -- todo
          let bs' = bjoins bs (unifyPattern d p)
          modStories $ \_ -> pre <> [Story bs' os] <> rest
        Query (User i (Right p)) -> do
          d <- gets (map snd . db) -- todo
          let bs' = bjoins bs (unifyPattern d p)
          modStories $ \_ -> pre <> [Story bs $ Query (User i (Left bs')) : os] <> rest
        _ -> throw BadInput
step (Choose rule choices) = do
  stories <- gets stories
  case splitAt (rule-1) stories of
    (_, []) -> pure ()
    (pre, Story _ (o : os) : rest) ->
      case o of
        Query (User _ (Left cs)) -> do
          let bs' = map (\i -> cs !! (i-1)) choices
          modStories $ \_ -> pre <> [Story bs' os] <> rest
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

ins p ts = Insert (Pattern (Pred p) ts)

main = evalStateT main' testState

testState = DbStateRec
  { counter=0
  , db= []
  , stories= [
      mkStory
        [ ins "p" ["a", "b"]
        , Insert $ Pattern (Pred "p") ["b", "a"]
        ],
      chooseP,
      mkStory [
        Query $ ActorObject $ Pattern "p" [TermVar "X", TermVar "Y"],
        Insert $ Pattern "q" [TermVar "X", TermVar "Y"]
      ]] }

main' :: StateT (DbStateRec Db) IO ()
main' = do
    f <- liftIO $ readFile fileName
    forM_ (lines f) (\x -> doLine x >> handleTrivial)
    go

  where
    printState = do
      db <- gets db
      liftIO $ putStrLn $
        "db: " <> show db
        -- <>"\nstories:\n" <> indentation <> unlines (map show stories)

    handleTrivial = do
      st <- gets stories
      case pickAny (isEmptyStory . snd) (enumerate st) of
        (Just (i, _), _) -> do
          doLine (show i) -- todo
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
          (liftIO getLine) >>= doLine
          go

    indentation = "  "

    prompt = do
      liftIO $ putStrLn "---"
      printState
      stories <- gets stories
      forM_ (enumerate stories) $ \(i,q) ->
        liftIO $ putStrLn $
          indentation <> show i <> ": " <> show q

    --doLine :: IORef RefType -> String -> IO ()
    doLine line = do
      case parseCommand line of
        Left e -> liftIO $ putStrLn $ "error: " <> e
        Right p -> step p
