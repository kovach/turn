{-# LANGUAGE FunctionalDependencies, OverloadedStrings #-}
module REPL where

import Control.Monad
import Control.Monad.State
import System.IO

import Types
import Join
import ParserCombinator

fileName = "test.log"

data Command
  = Step Int
  | Choose Int [Int]

parseCommand  :: String -> Either Error Command
parseCommand str = fst <$> unParser p str
  where
    p :: Parser Command
    p = ((Step <$> nat)) <|> ((string "c") *> (Choose <$> (ws1 *> nat ) <*> (many (ws1 *> nat))))

data Assertion
  = Moment { scope :: Term, momentId :: Var, pattern :: Pattern }
  | Object { scope :: Term, pattern :: Pattern }
  deriving (Eq, Show)

data Actor
  = User Id (Either [Binding] Pattern)
  | QueryObjects Pattern
  | QueryMoments Timestamp Pattern
  deriving (Eq, Show)

data Operation
  = Posit Assertion
  | Query Actor
  deriving (Eq, Show)

data Story = Story
  { storyContext :: [Binding],
    storyBody :: [Operation] }
  deriving (Show, Eq)

data DbEntry = DbEntry
  { timestamp :: Timestamp
  , entryParent :: Scope
  , entryTuple :: BasicTuple }
  deriving (Show, Eq)

type Db = [DbEntry]

data DbStateRec db = DbStateRec
  { counter :: Int
  , db :: db
  , stories :: [Story]
  }
  deriving (Eq)

emptyDbRec :: DbStateRec Db
emptyDbRec = DbStateRec 0 [] []

fresh :: MonadState (DbStateRec db) m => m Int
fresh = do
  v <- gets counter
  modify $ \s -> s { counter = v + 1 }
  pure v
freshMomentId n = do
  v <- gets counter
  modify $ \s -> s { counter = v + 1 }
  pure $ n <> show v
insert :: MonadState (DbStateRec Db) m => Scope -> BasicTuple -> m ()
insert sc t = do
  i <- fresh
  modify $ \s -> s { db = DbEntry i sc t : db s }

insertMoment :: MonadState (DbStateRec Db) m => Scope -> BasicTuple -> m Scope
insertMoment sc (BasicTuple p ts) = do
  i <- fresh
  name <- freshMomentId "todo"
  modify $ \s -> s { db = DbEntry i sc (BasicTuple p (ValScope name : ts)) : db s }
  pure name

isEmptyBranch (Story [] _) = True
isEmptyBranch _ = False
isEmptyStory (Story _ []) = True
isEmptyStory _ = False

modStories f = modify $ \s -> s { stories = f (stories s) }
putStories s = modStories (\_ -> s)

step :: MonadState (DbStateRec Db) m => Command -> m ()
step (Step n) = do
  stories <- gets stories
  case splitAt (n-1) stories of
    (_, []) -> pure ()
    (pre, Story _ [] : rest) -> putStories $ pre <> rest
    (pre, Story bs (o : os) : rest) ->
      case o of
        Posit (Object sc p) -> do
          --let db' = foldr (\b acc -> substitute b p : acc) db bs in
          forM_ bs $ \b -> let ValScope x = subTerm b sc in insert x (substitute b p)
          putStories $ pre <> [Story bs os] <> rest
        Posit (Moment sc it p) -> do
          bs' <- mapM (\b -> let ValScope x = subTerm b sc in do
            name <- insertMoment x (substitute b p)
            pure $ extend b it (ValScope name)) bs
          putStories $ pre <> [Story bs' {- !block on next state : -}os] <> rest
          pure ()
        Query (QueryMoments ts p) -> do
          d <- gets (map entryTuple . filter ((> ts) . timestamp) . db) -- todo: takeWhile
          current <- gets counter
          let bs' = bjoins bs (unifyPattern d p)
          putStories $ pre <> [Story bs (Query (QueryMoments current p) : os), Story bs' os] <> rest
        Query (QueryObjects p) -> do
          d <- gets (map entryTuple . db) -- todo
          let bs' = bjoins bs (unifyPattern d p)
          putStories $ pre <> [Story bs' os] <> rest
        Query (User i (Right p)) -> do
          d <- gets (map entryTuple . db) -- todo
          let bs' = bjoins bs (unifyPattern d p)
          putStories $ pre <> [Story bs $ Query (User i (Left bs')) : os] <> rest
        Query (User _ (Left _)) -> pure () -- incorrect
step (Choose rule choices) = do
  stories <- gets stories
  case splitAt (rule-1) stories of
    (_, []) -> pure ()
    (pre, Story _ (o : os) : rest) ->
      case o of
        Query (User _ (Left cs)) -> do
          let bs' = map (\i -> cs !! (i-1)) choices
          putStories $ pre <> [Story bs' os] <> rest
        _ -> error "todo"
    _ -> pure () -- incorrect

enumerate :: [a] -> [(Int, a)]
enumerate = zip [1..]

pickAny :: (a -> Bool) -> [a] -> (Maybe a, [a])
pickAny _ [] = (Nothing, [])
pickAny p (x : xs) | p x = (Just x, xs)
pickAny p (x : xs) = let (r, xs') = pickAny p xs in (r, x : xs')

mkStory s = Story [emptyBinding] s

defaultScope = TermLit $ LitScope "root"
object = Object defaultScope

chooseP = mkStory
  [ Query $ User "" $ Right $ Pattern "p" [TermVar "X", TermVar "Y"]
  , Posit $ object $ Pattern "choice" [TermVar "X", TermVar "Y"] ]

ins p ts = Posit $ object (Pattern (Pred p) ts)

main = evalStateT main' testState

testState = DbStateRec
  { counter=0
  , db= []
  , stories= [
      mkStory
        [ ins "p" ["a", "b"]
        , Posit $ object $ Pattern (Pred "p") ["b", "a"]
        ],
      chooseP,
      mkStory [
        Query $ QueryObjects $ Pattern "p" [TermVar "X", TermVar "Y"],
        Posit $ object $ Pattern "q" [TermVar "X", TermVar "Y"]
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
      modStories $ filter (not . isEmptyBranch)
      st1 <- gets stories
      case pickAny (isEmptyStory . snd) (enumerate st1) of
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

    doLine line = do
      case parseCommand line of
        Left e -> liftIO $ putStrLn $ "error: " <> e
        Right p -> do
          s0 <- get
          step p
          s <- get
          if (s0 == s) then (liftIO $ putStrLn "no change!") else pure ()

{- next:
[x]generate scopes
elaborated query notation
tuple scope on insert/begin
compute db view from scope
query scope update on match moment
note blockers
  ?determined by scope
compute blocks
-}
