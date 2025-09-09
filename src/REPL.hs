{-# LANGUAGE ScopedTypeVariables, FunctionalDependencies, OverloadedStrings #-}
module REPL where

import Control.Monad
import Control.Monad.State
import System.IO
import Data.Maybe
import System.Environment

import Types
import qualified Binding as B
import Join
import ParserCombinator
import qualified EpisodeParser as P
import Episode

fileName = "test.log"

emptyDbRec :: DbStateRec Db
emptyDbRec = DbStateRec 0 [] []

isEmptyBranch (StoryRec [] _) = True
isEmptyBranch _ = False
isEmptyStory (StoryRec _ []) = True
isEmptyStory _ = False

modStories f = modify $ \s -> s { stories = f (stories s) }
putStories s = modStories (\_ -> s)


notDone :: Monad m => m Bool
notDone = pure False
done :: Monad m => m Bool
done = pure True

step :: MonadState (DbStateRec Db) m => Command -> m Bool
step (Step n) = do
  stories <- gets stories
  case splitAt (n-1) stories of
    (_, []) -> notDone
    (pre, StoryRec _ [] : rest) -> putStories (pre <> rest) >> notDone
    (pre, StoryRec bs (o : os) : rest) -> do
      srs <- case o of
               Posit (AssObject (ElabObj sc p)) -> do
                 forM_ bs $ \b ->
                   case subTerm b sc of
                     ValScope x -> insert x (substitute b p)
                     e -> error $ show e
                 pure [StoryRec bs os]
               Posit (AssMoment (ElabMom par (TermVar itVar) {-ignore stage-}_ p)) -> do
                 bs' <- mapM (\b ->
                   let ValScope parVal = subTerm b par
                   in do
                     -- todo
                     name <- insertMoment (0) parVal (substitute b p)
                     pure $ B.extend b itVar (ValScope name)) bs
                 pure [StoryRec bs' {- !block on next state : -}os]
               Posit e -> error $ "bad posit: " <> show e
               Query (QueryMoments ts p) -> do
                 current <- gets counter
                 d <- gets db
                 let bs' = flip concatMap bs $ \b -> selectMoments b ts p d
                 pure [ StoryRec bs (Query (QueryMoments current p) : os)
                   , StoryRec bs' os]
               Query (QueryObjects p) -> do
                 d <- gets db
                 let bs' = flip concatMap bs $ \b -> selectObjects b p d
                 pure $ [StoryRec bs' os]
               Query (User i (Right p)) -> do
                 d <- gets db
                 --let bs' = bjoins bs (unifyPattern d p)
                 let bs' = flip concatMap bs $ \b -> selectObjects b p d
                 pure [StoryRec bs $ Query (User i (Left bs')) : os]
               Query (User _ (Left _)) -> pure [StoryRec bs (o:os)] -- incorrect
      putStories (pre <> srs <> rest)
      notDone

step (Choose rule choices) = do
  stories <- gets stories
  case splitAt (rule-1) stories of
    (_, []) -> notDone
    (pre, StoryRec _ (o : os) : rest) ->
      case o of
        Query (User _ (Left cs)) -> do
          let bs' = map (\i -> cs !! (i-1)) choices
          putStories (pre <> [StoryRec bs' os] <> rest)
          notDone
        _ -> error "todo"
    _ -> notDone -- incorrect

step (Assert numTuples) = do
  d <- gets db
  let n = length d
  if (n /= numTuples) then error $ "expected " <> show numTuples <> " but saw " <> show n <> " in db:\n" <> unlines (map show d)
                      else notDone

step (Advance ts) = do
  bt <- delete ts
  insertSuccessor bt
  notDone
step Exit = done

enumerate :: [a] -> [(Int, a)]
enumerate = zip [1..]

pickAny :: (a -> Bool) -> [a] -> (Maybe a, [a])
pickAny _ [] = (Nothing, [])
pickAny p (x : xs) | p x = (Just x, xs)
pickAny p (x : xs) = let (r, xs') = pickAny p xs in (r, x : xs')

mkStory s = StoryRec [B.empty] s

defaultScope = TermLit $ LitScope []
object y = AssObject (ObjectPattern (Just (TermLit (LitScope []))) y)

elabVar :: MonadState (DbStateRec Db) m => Maybe Term -> m Term
elabVar Nothing = freshVar
elabVar (Just v) = pure v

rootScopeTerm = TermLit (LitScope [])

parseStory :: forall m. MonadState (DbStateRec Db) m => String -> m StoryRec
parseStory = (StoryRec [B.empty] <$>) . elabStory rootScopeTerm . assertParse P.story

elabStory :: forall m. MonadState (DbStateRec Db) m => Term -> Story -> m Story
elabStory parent s = concat <$> mapM (elabOperation parent) s
  where
    elabObjectPattern par0 (ObjectPattern par p) = do
      let par' = Just $ fromMaybe par0 par
      pure $ ObjectPattern par' p
    elabMomentPattern par0 (MomentPattern par it st p ms) = do
      let par' = Just $ fromMaybe par0 par
      itVar <- elabVar it
      let it' = Just itVar
      rest <- case ms of
                Just ms' -> elabStory itVar ms'
                _ -> pure []
      pure $ (MomentPattern par' it' st p Nothing, rest)
    elabOperation par (Posit (AssMoment p)) = do
      (p', ps) <- elabMomentPattern par p
      pure $ [Posit (AssMoment p')] <> ps
    elabOperation par (Posit (AssObject op)) = do
      op' <- elabObjectPattern par op
      pure $ [Posit (AssObject op')]
    elabOperation par (Query (QueryObjects op)) = do
      op' <- elabObjectPattern par op
      pure $ [Query (QueryObjects (op'))]
    elabOperation par (Query (QueryMoments ts p)) = do
      (p', ps) <- elabMomentPattern par p
      pure $ [Query (QueryMoments ts (p'))] <> ps
    elabOperation par (Query (User t (Right p))) = do
      p' <- elabObjectPattern par p
      pure $ [Query (User t (Right p'))]
    elabOperation _ x = pure [x]

pairs (a : b : rs) = (a,b) : pairs rs
pairs [_] = error "requires even number of arguments"
pairs _ = []

-- todo load script
runTests = forM_ files $ \fn -> do
    readFile fn >>= \f -> evalStateT (main' f) emptyState
  where
    files = ["tests/1.log", "tests/2.log", "tests/3.log"]

main = runTests

main1 :: IO ()
main1 = do
  args <- pairs <$> getArgs
  f <- case lookup "--file" args of
    Just fn -> readFile fn
    Nothing -> pure "" -- readFile fileName
  evalStateT (main' f) emptyState

emptyState = DbStateRec
    { counter=0
    , db= []
    , stories= [] }

loadFile :: String -> StateT (DbStateRec Db) IO [Command]
loadFile f = do
  let (stories, commands) = assertParse P.inputFile f
  stories' <- mapM ((StoryRec [B.empty] <$>) . elabStory rootScopeTerm) stories
  modify $ \s -> s { stories = stories' }
  pure commands

class PP a where
  pp :: a -> String

instance PP Db where
  pp = unlines . map pp
instance PP DbEntry where
  pp DbEntry{timestamp, entryTuple} =
    show timestamp <> ":" <> show entryTuple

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
      modStories $ filter (not . isEmptyBranch)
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

{-
basics
  new val
  compute if stage blocked
engine
  datalog
expressions
  sub-story
  predicate values
  choice actor syntax
-}
