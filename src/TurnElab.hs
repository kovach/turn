{-# LANGUAGE OverloadedStrings #-}
module TurnElab where

import Control.Monad.State
import Data.Maybe

import Types
import Core (Db, DbStateRec, freshVar)
import Turn
import qualified Parse as P

elabVar :: MonadState (DbStateRec Db) m => Maybe Term -> m Term
elabVar Nothing = freshVar
elabVar (Just v) = pure v

flattenStory :: MonadState (DbStateRec Db) m => Term -> Story -> m Story
flattenStory root = (concat <$>) . mapM (flattenStmt root)

flattenPattern par (TScopedPattern sc it phase p) = do
  let sc' = Just $ fromMaybe par sc
  itVar <- elabVar it
  let it' = Just itVar
  let mp' = TScopedPattern sc' it' phase p
  pure (mp', itVar)

flattenIO (IOExpr pre post) =
    pure $ map fixPre pre <> map fixPost post
  where
    fixPre (TermPred p : rest) = TermPosPred p : rest
    fixPost = id

flattenStmt :: MonadState (DbStateRec Db) m => Term -> S -> m Story
flattenStmt root = \case
  SingleQuery pat ms -> do
    (pat', it) <- flattenPattern root pat
    is <- case ms of
      Nothing -> pure []
      Just s -> flattenStory it s
    pure $ [SingleQuery pat' Nothing] <> is
  Query q -> pure $ storyOfQuery q
  -- hmm
  --Posit pat mio -> do
  --  (pat', it) <- flattenPattern root pat
  --  is <- case mio of
  --    Nothing -> pure []
  --    Just s -> flattenIO s
  --  pure $ [Posit pat' Nothing] -- <> is
  x -> pure [x]

ofQuery :: Query -> [P.Word Term]
ofQuery = concatMap ofTerm
  where
    ofTerm :: Term -> [P.Word Term]
    ofTerm (TermPred p) = [P.WPred p]
    ofTerm (TermPosPred (Pred p)) = [P.WPred (Pred $ "+" <> p)]
    ofTerm t@(TermVar _) = [P.WTerm (P.Term t)]
    ofTerm t@(TermLit _) = [P.WTerm (P.Term t)]
    ofTerm (TermQuery q) = [P.WPush] <> ofQuery q <> [P.WPop]

--toWords :: Query -> [P.Word Term]
--toWords = map ok
--  where
--    ok (TermPred p) = P.WPred p
--    ok (TermPosPred (Pred p)) = P.WPred (Pred $ "+" <> p)
--    ok t = P.WTerm (P.Term t)

ofAtoms :: [P.Atom Term] -> Story
ofAtoms = map ok
  where
    ok (P.Atom (Pred ('+':p)) ts) =
      Posit (TScopedPattern Nothing Nothing Done (Pattern (Pred p) (map fix ts))) Nothing
    ok (P.Atom p ts) =
      SingleQuery (TScopedPattern Nothing Nothing Done (Pattern p (map fix ts))) Nothing
    fix (P.Term a) = a
    fix (P.TermVar v) = TermVar v

storyOfQuery :: Query -> Story
storyOfQuery q =
  let
    ws = ofQuery q
    [P.Success0 q'] = P.run1 (sch1) ws
    out = ofAtoms q'
  in out

sch1 :: P.Schema
sch1 = P.toSchema
  [ ("on", 2), ("with", 2)
  , ("sees", 3)
  , ("cat", 1), ("shelf", 1), ("telescope", 1)
  , ("location", 2)
  , ("range", 3)
  ]

