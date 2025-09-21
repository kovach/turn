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
    elabMomentPattern scope (MomentPattern par it st p ms) = do
      let par' = Just $ fromMaybe scope par
      itVar <- elabVar it
      let it' = Just itVar
      let mp' = MomentPattern par' it' st p Nothing
      case ms of
        Just (CallPattern input output) -> do
          input' <- flattenNesting itVar input
          output' <- flattenNesting itVar output
          pure (mp', input', output')
        _ -> pure (mp', [], [])
    elabOperation par (Posit (AssMoment p)) = do
      (p', is, os) <- elabMomentPattern par p
      pure $ [Posit (AssMoment p')] <> is <> os -- TODO
    elabOperation par (Posit (AssObject op)) = do
      op' <- elabObjectPattern par op
      pure $ [Posit (AssObject op')]
    elabOperation par (Query (QueryObjects op)) = do
      op' <- elabObjectPattern par op
      pure $ [Query (QueryObjects (op'))]
    elabOperation par (Query (QueryMoments ts p)) = do
      (p', is, os) <- elabMomentPattern par p
      case os of
        [] -> pure ()
        _ -> error "invalid query pattern"
      pure $ [Query (QueryMoments ts (p'))] <> is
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

    elabMomentPattern (MomentPattern par it st p Nothing) = do
      (ps1, par') <- elabMaybeTerm par
      (ps2, it') <- elabMaybeTerm it
      (ps3, p') <- elabPattern p
      pure $ (addPar par (ps1 <> ps2 <> ps3), MomentPattern par' it' st p' Nothing)
    elabMomentPattern (MomentPattern _ _ _ _ (Just _)) = error ""

    toQuery = map $ Query . QueryObjects
    elabOperation (Posit (AssMoment p)) = do
      (ps, p') <- elabMomentPattern p
      pure $ toQuery ps <> [Posit (AssMoment p')]
    elabOperation (Posit (AssObject p)) = do
      (ps, p') <- elabObjectPattern p
      pure $ toQuery ps <> [Posit (AssObject p')]
    elabOperation (Query (QueryObjects p)) = do
      (ps, p') <- elabObjectPattern p
      pure $ toQuery ps <> [Query (QueryObjects p')]
    elabOperation (Query (QueryMoments ts p)) = do
      (ps, p') <- elabMomentPattern p
      pure $ toQuery ps <> [Query (QueryMoments ts p')]
    elabOperation (Query (User t (Right ps))) = do
      ps' <- elabObjectPatterns ps
      pure $ [Query (User t (Right ps'))]
    elabOperation x = pure [x]

rootScopeTerm = TermLit (LitScope [])

elabStory s0 = do
  s1 <- flattenNesting rootScopeTerm s0
  flattenPredicateVars s1
