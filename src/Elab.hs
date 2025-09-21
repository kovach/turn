module Elab where

import Control.Monad.State
import Data.Maybe

import Types
import Episode

elabVar :: MonadState (DbStateRec Db) m => Maybe Term -> m Term
elabVar Nothing = freshVar
elabVar (Just v) = pure v

flattenNesting :: forall m. MonadState (DbStateRec Db) m => Term -> Story -> m Story
flattenNesting s = (concat <$>) . mapM (elabOperation s)
  where
    elabObjectPattern scope (ObjectPattern par p) = do
      let par' = Just $ fromMaybe scope par
      pure $ ObjectPattern par' p
    elabMomentPattern scope (MomentPattern par it st p) = do
      let par' = Just $ fromMaybe scope par
      itVar <- elabVar it
      let it' = Just itVar
      let mp' = MomentPattern par' it' st p
      pure (mp', itVar)
    elabOperation par (Posit (PositMoment p ms)) = do
      (p', it) <- elabMomentPattern par p
      case ms of
        Just (PositNestPattern input output) -> do
          let input' = map (Posit . PositObject . ObjectPattern (Just it)) input
          let output' = map (Query . QueryObjects . ObjectPattern (Just it)) output
          pure $ [Posit (PositMoment p' Nothing)] <> input' <> output' -- TODO
        _ -> pure $ [Posit (PositMoment p' Nothing)]
    elabOperation par (Posit (PositObject op)) = do
      op' <- elabObjectPattern par op
      pure $ [Posit (PositObject op')]
    elabOperation par (Query (QueryObjects op)) = do
      op' <- elabObjectPattern par op
      pure $ [Query (QueryObjects (op'))]
    elabOperation par (Query (QueryMoments ts p ms)) = do
      (p', it) <- elabMomentPattern par p
      is <- case ms of
        Just (QueryNestPattern v) -> flattenNesting it v
        _ -> pure []
      pure $ [Query (QueryMoments ts p' Nothing)] <> is
    elabOperation par (Query (User t (Right ps))) = do
      ps' <- mapM (elabObjectPattern par) ps
      pure $ [Query (User t (Right ps'))]
    elabOperation _ x = pure [x]

flattenPredicateVars :: forall m. MonadState (DbStateRec Db) m => Story -> m Story
flattenPredicateVars = (concat <$>) . mapM (elabOperation)
  where
    elabTerm :: Term -> m ([Pattern], Term)
    elabTerm t@(TermVar _) = pure ([], t)
    elabTerm t@(TermLit _) = pure ([], t)
    elabTerm (TermPred p) = do
      x <- freshVar' "X"
      pure ([Pattern p [x]], x)
    elabTerm (TermQuery _) = error ""

    elabMaybeTerm (Just t) = do
      (pr, t') <- elabTerm t
      pure (pr, Just t')
    elabMaybeTerm Nothing = pure ([], Nothing)
    appOne (ps, p) = ps <> [p]
    elabPattern (Pattern pr ts) = do
      x <- mapM elabTerm ts
      let (ps, ts') = unzip x
      pure $ (concat ps, Pattern pr ts')
    addPar par = map (ObjectPattern par)
    elabObjectPattern :: ObjectPattern -> m ([ObjectPattern], ObjectPattern)
    elabObjectPattern (ObjectPattern par p) = do
      (ps1, par') <- elabMaybeTerm par
      (ps2, p') <- elabPattern p
      pure $ (addPar par (ps1 <> ps2), ObjectPattern par' p')
    elabObjectPatterns ps = do
      xs <- mapM elabObjectPattern ps
      pure $ concat (map appOne xs)

    elabMomentPattern (MomentPattern par it st p) = do
      (ps1, par') <- elabMaybeTerm par
      (ps2, it') <- elabMaybeTerm it
      (ps3, p') <- elabPattern p
      pure $ (addPar par (ps1 <> ps2 <> ps3), MomentPattern par' it' st p')

    toQuery = map $ Query . QueryObjects
    elabOperation (Posit (PositMoment p Nothing)) = do
      (ps, p') <- elabMomentPattern p
      pure $ toQuery ps <> [Posit (PositMoment p' Nothing)]
    elabOperation (Posit (PositObject p)) = do
      (ps, p') <- elabObjectPattern p
      pure $ toQuery ps <> [Posit (PositObject p')]
    elabOperation (Query (QueryObjects p)) = do
      (ps, p') <- elabObjectPattern p
      pure $ toQuery ps <> [Query (QueryObjects p')]
    elabOperation (Query (QueryMoments ts p Nothing)) = do
      (ps, p') <- elabMomentPattern p
      pure $ toQuery ps <> [Query (QueryMoments ts p' Nothing)]
    elabOperation (Query (User t (Right ps))) = do
      ps' <- elabObjectPatterns ps
      pure $ [Query (User t (Right ps'))]
    elabOperation x = pure [x]

rootScopeTerm = TermLit (LitScope [])

elabStory s0 = do
  s1 <- flattenNesting rootScopeTerm s0
  flattenPredicateVars s1
