{-# LANGUAGE FunctionalDependencies, OverloadedStrings #-}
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
        Posit (AssObject (ElabObj sc p)) -> do
          --let db' = foldr (\b acc -> substitute b p : acc) db bs in
          forM_ bs $ \b ->
            case subTerm b sc of
              ValScope x -> insert x (substitute b p)
              e -> error $ show e
          putStories $ pre <> [Story bs os] <> rest
        Posit (AssMoment (ElabMom par (TermVar itVar) p)) -> do
          bs' <- mapM (\b ->
            let ValScope parVal = subTerm b par
            in do
              name <- insertMoment parVal (substitute b p)
              pure $ B.extend b itVar (ValScope name)) bs
          putStories $ pre <> [Story bs' {- !block on next state : -}os] <> rest
          pure ()
        Posit e -> error $ "bad posit: " <> show e
        --Query (QueryMoments ts em@(ElabMom par it p)) -> do
        --  --d <- gets (map entryTuple . filter ((> ts) . timestamp) . db) -- todo: takeWhile
        --  let ValScope parVal = subTerm b par
        --  d <- gets (localMomDb parVal . db)
        --  current <- gets counter
        --  let bs' = bjoins bs (unifyPattern d p)
        --  putStories $ pre <> [Story bs (Query (QueryMoments current em) : os), Story bs' os] <> rest
        Query (QueryMoments ts p) -> do
          current <- gets counter
          d <- gets db
          let bs' = flip concatMap bs $ \b -> selectMoments b ts p d
          putStories $ pre <> [Story bs (Query (QueryMoments current p) : os), Story bs' os] <> rest
        Query (QueryObjects p) -> do
          d <- gets db
          let bs' = flip concatMap bs $ \b -> selectObjects b p d
          putStories $ pre <> [Story bs' os] <> rest
        Query (User i (Right p)) -> do
          d <- gets db
          --let bs' = bjoins bs (unifyPattern d p)
          let bs' = flip concatMap bs $ \b -> selectObjects b p d
          putStories $ pre <> [Story bs $ Query (User i (Left bs')) : os] <> rest
        Query (User _ (Left _)) -> pure () -- incorrect
        Query _ -> error "bad query"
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
step (Assert numTuples) = do
  d <- gets db
  let n = length d
  if (n /= numTuples) then error $ "expected " <> show numTuples <> " but saw " <> show n <> " in db:\n" <> unlines (map show d)
                      else pure ()

enumerate :: [a] -> [(Int, a)]
enumerate = zip [1..]

pickAny :: (a -> Bool) -> [a] -> (Maybe a, [a])
pickAny _ [] = (Nothing, [])
pickAny p (x : xs) | p x = (Just x, xs)
pickAny p (x : xs) = let (r, xs') = pickAny p xs in (r, x : xs')

mkStory s = Story [B.empty] s

defaultScope = TermLit $ LitScope []
object y = AssObject (ObjectPattern (Just (TermLit (LitScope []))) y)

elabVar :: MonadState (DbStateRec Db) m => Maybe Term -> m Term
elabVar Nothing = freshVar
elabVar (Just v) = pure v

parseStory :: MonadState (DbStateRec Db) m => String -> m Story
parseStory = fixStory . assertParse P.story
  where
    fixStory s = do
      x <- mapM fixOperation $ storyBody s
      pure $ s { storyBody = x }
    fixObjectPattern (ObjectPattern par p) = do
      let par' = Just $ fromMaybe (TermLit (LitScope [])) par
      pure $ ObjectPattern par' p
    fixMomentPattern (MomentPattern par it p) = do
      let par' = Just $ fromMaybe (TermLit (LitScope [])) par
      it' <- Just <$> elabVar it
      pure $ MomentPattern par' it' p
    fixOperation (Posit (AssMoment p)) = do
      p' <- fixMomentPattern p
      pure $ Posit (AssMoment p')
    fixOperation (Posit (AssObject op)) = do
      op' <- fixObjectPattern op
      pure $ Posit (AssObject op')
    fixOperation (Query (QueryObjects op)) = do
      op' <- fixObjectPattern op
      pure $ Query (QueryObjects (op'))
    fixOperation (Query (QueryMoments ts p)) = do
      p' <- fixMomentPattern p
      pure $ Query (QueryMoments ts (p'))
    fixOperation (Query (User t (Right p))) = do
      p' <- fixObjectPattern p
      pure $ Query (User t (Right p'))
    fixOperation x = pure $ x

pairs (a : b : rs) = (a,b) : pairs rs
pairs [_] = error "requires even number of arguments"
pairs _ = []

-- todo load script
--runTests = forM_ files $ \fn -> do
--    readFile fn >>= \f -> evalStateT (main' f) testState
--  where
--    files = ["tests/1.log"]

main :: IO ()
main = do
  args <- pairs <$> getArgs
  f <- case lookup "--file" args of
    Just fn ->
      readFile fn
    Nothing -> pure "" -- readFile fileName
  evalStateT (main' f) emptyState

emptyState = DbStateRec
    { counter=0
    , db= []
    , stories= [] }

initTestState = do
  s1 <- parseStory "+p 'a 'b, +p 'b 'a"
  s2 <- parseStory "?['you](p X Y), +choice X Y"
  s3 <- parseStory "?p X Y, +q X Y"
  modify $ \s -> s { stories = [s1,s2,s3] }

main' :: String -> StateT (DbStateRec Db) IO ()
main' f = do
    initTestState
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
      case fullParse P.command line of
        Left e -> liftIO $ putStrLn $ "error: " <> e
        Right p -> do
          s0 <- get
          step p
          s <- get
          if (s0 == s) then (liftIO $ putStrLn "no change!") else pure ()

{- next:
-}
