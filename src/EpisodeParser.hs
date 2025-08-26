module EpisodeParser where

import ParserCombinator
import qualified Types as T
import qualified Episode as E
import Prelude hiding (pred)

pred :: Parser T.Pred
pred = T.Pred <$> predicate

-- X | pred
term :: Parser T.Term
term = v <|> p <|> n <|> sym
  where
    v = (T.TermVar <$> variable)
    p = (T.TermPred <$> pred)
    n = (T.TermLit . T.LitInt <$> nat)
    sym = char '\'' *> (T.TermLit . T.LitSym <$> identifier)

-- pred X Y
pattern :: Parser T.Pattern
pattern = T.Pattern <$> pred <*> (many (ws1 *> term))

-- [T]foo X
-- [T]foo[It] X
assertion :: Parser E.Assertion
assertion = obj <|> mom
  where
    obj = do
      sc <- (brackets term)
      p <- pred
      ts <- many (ws1 *> term)
      pure $ E.Object sc (T.Pattern p ts)

    p1 = do
      t <- term
      _ <- char ':'
      it <- variable
      pure (t, it)

    mom = do
      (sc, it) <- (brackets p1)
      p <- pred
      ts <- many (ws1 *> term)
      pure $ E.Moment sc it (T.Pattern p ts)

actor = user <|> obj <|> mom
  where
    user = E.User <$> brackets predicate <*> (parens $ Right <$> pattern)
    obj = E.QueryObjects <$> pattern
    mom = char '~' *> (E.QueryMoments 0 <$> pattern)

operation = (E.Posit <$> posit) <|> (E.Query <$> query)
  where
    posit = char '+' *> assertion
    query = char '?' *> actor

story = E.Story [T.emptyBinding] <$> commaSep operation

command :: Parser E.Command
command = step <|> choose <|> assert
  where
    step = (E.Step <$> nat)
    choose = ((string "c") *> (E.Choose <$> (ws1 *> nat ) <*> (many (ws1 *> nat))))
    assert = string "assert" *> ws1 *> (E.Assert <$> nat)

test2 = map (unParser story)
  [ "+[Root]edge 1 2, +[Root]edge 2 3, ?edge A B"
  , "+[Root:X]foo 1, +[X]bar 2, ?[player](edge E)" ]
