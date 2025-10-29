{-# LANGUAGE OverloadedStrings #-}
module TurnElab where
-- TODO: paper deadline disaster area

import Data.Maybe

import Types
import qualified Core as C
import Turn
import qualified Parse as P

convert s = toCore <$> flattenStory rootScopeTerm (map rewritePredicates s)

-- assumes s has been flattened
toCore :: Story -> C.Story
toCore = map go
  where
    go (MomentQuery pat Nothing) =
      case s_stage pat of
        -- Fact -> C.Query C.ObjectQuery (convertPattern pat)
        _ -> C.Query (C.EpisodeQuery 0) (convertPattern pat)
    go (ObjectQuery pat) = C.Query C.ObjectQuery (convertObjectPattern pat)
    go (Posit pat Nothing) = C.Posit (convertPattern pat)
    go (Choose' act qs) = C.Choose' act (Right $ map fix qs)
      where
        fix (MomentQuery pat Nothing) = convertPattern pat
        fix e = error $ "todo: " <> show e
    go (Sub _) = C.Noop
    go (Stop _) = error "todo"
    go c = error $ "incorrect:\n" <> show c

convertPattern :: ScopedPattern -> C.ScopedPattern
convertPattern (ScopedPattern (Just t1) (Just t2) phase pat) = C.ScopedPattern t1 t2 phase pat

-- flattenStory :: MonadState (DbStateRec Db) m => Term -> Story -> m Story
flattenStory root = (concat <$>) . mapM (flattenStmt root)

flattenPattern par (ScopedPattern sc it phase p) = do
  let sc' = Just $ fromMaybe par sc
  itVar <- elabVar it
  let it' = Just itVar
  let mp' = ScopedPattern sc' it' phase p
  pure (mp', itVar)

-- elabVar :: MonadState (DbStateRec Db) m => Maybe Term -> m Term
elabVar Nothing = C.freshVar
elabVar (Just v) = pure v

-- make Posits place their data at the root scope, by default
rewritePredicates = \case
    Posit sp nested ->
      let spp = s_pattern sp
          pred' = fixPred (corePatternPred spp)
      in Posit (sp { s_pattern =  spp { corePatternPred = pred' } }) nested
    Query q -> Query $ map fixTerm q
    s -> s
  where
    fixPred = \case
      Pred p -> ScopedPred "" p
      p -> p
    fixTerm = \case
      TermPosPred p -> TermPosPred $ fixPred p
      t -> t

-- todo: handle all terms
-- flattenStmt :: MonadState (DbStateRec Db) m => Term -> S -> m Story
flattenStmt root = \case
  Query q -> pure $ storyOfQuery q
  MomentQuery pattern ms -> do
    (pattern', it) <- flattenPattern root pattern
    is <- case ms of
      Nothing -> pure []
      Just s -> flattenStory it s
    pure $ [MomentQuery pattern' Nothing] <> is
  Posit pattern mio -> do
    (pattern', it) <- flattenPattern root pattern
    is <- case mio of
      Nothing -> pure []
      Just s -> flattenIO it s
    pure $ [Posit pattern' Nothing] <> is
  Choose' t s -> do
    s' <- flattenStory root s
    pure $ [Choose' t s']
  Sub s -> do
    s' <- flattenStory root s
    pure $ [Sub s']
  x -> pure [x]

flattenIO par (IOExpr pre post) = do
    let pre' = concatMap storyOfQuery $ map fixPre pre
    let post' = concatMap storyOfQuery $ map fixPost post
    a <- flattenStory par pre'
    b <- flattenStory par post'
    pure $ a <> b
  where
    fixPre (TermPred p : rest) = TermPosPred p : rest
    fixPre [] = []
    fixPost = id

-- ! Apply OOOPS parsing
storyOfQuery :: Query -> Story
storyOfQuery q =
  let
    ws = ofQuery q
    [P.Success0 q'] = P.run1 (sch1) ws
    out = ofAtoms q'
  in out

ofQuery :: Query -> [P.Word Term]
ofQuery = concatMap ofTerm
  where
    ofTerm :: Term -> [P.Word Term]
    ofTerm (TermPred p) = [P.WPred p]
    ofTerm (TermPosPred (Pred p)) = [P.WPred (Pred $ "+" <> p)]
    ofTerm t@(TermVar _) = [P.WTerm (P.Term t)]
    ofTerm t@(TermLit _) = [P.WTerm (P.Term t)]
    ofTerm (TermQuery q) = [P.WPush] <> ofQuery q <> [P.WPop]
    -- intentionally incomplete for now

ofAtoms :: [P.Atom Term] -> Story
ofAtoms = map ok
  where
    ok (P.Atom (Pred ('+':p)) ts) =
      Posit (ScopedPattern Nothing Nothing Pre (CorePattern (Pred p) (map fix ts))) Nothing
    ok (P.Atom p ts) =
      MomentQuery (ScopedPattern Nothing Nothing Fact (CorePattern p (map fix ts))) Nothing
    fix (P.Term a) = a
    fix (P.TermVar v) = TermVar v

sch1 :: P.Schema
sch1 = P.toSchema
  [ ("on", 2), ("with", 2)
  , ("sees", 3)
  , ("cat", 1), ("shelf", 1), ("telescope", 1)
  , ("location", 2)
  , ("range", 3)
  ]
