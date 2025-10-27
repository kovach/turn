module LocalDerive where

import Types
import Core hiding (step, fresh, freshVar)
import Derive

-- TODO combine with core
fresh :: Counter m => m Int
fresh = takeCounter

freshVar :: Counter m => m Term
freshVar = do
  v <- fresh
  pure $ TermVar ("v" <> show v)

-- Turn database tuples have two extra arguments: a scope and an id; making them "moment-tuples".
-- This function augments a rule's patterns to have these two in a canonical way.
--   modify body to match moment-tuples
--     scope: bound var, used to compute result scope [these are consumed by the `head` step]
--     id: ignored
--   modify head to create moment-tuples:
--     scope: computed as a max of the bound scopes
--     id: dummy value
localize :: Counter m => Rule -> m Rule
localize (Rule l r) = do
    (vs, l') <- unzip <$> mapM fixBody l
    r' <- mapM (fixHead vs) r
    pure $ Rule l' r'
  where
    fixBody (Pattern (CorePattern p vs) w) = do
      v1 <- freshVar
      pure $ (v1, Pattern (CorePattern p (v1 : blank : vs)) w)
    maxTerm vs = TermFn "maxScope" vs
    fixHead svars (Pattern (CorePattern p vs) w) = pure $
      Pattern (CorePattern p (maxTerm svars : TermLit (LitMoment ([], Pre)) : vs)) w
