module EpisodeParser where

import Prelude hiding (pred)
import Data.Maybe

import ParserCombinator
import qualified Types as T
import qualified Episode as E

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

-- foo
-- [S]foo
objectPattern :: Parser E.ObjectPattern
objectPattern = E.ObjectPattern <$> (optional thing) <*> pattern
  where
    thing = brackets term

stateMarker x = string "|" *> ws *> x <* ws <* string "|"
--stateMarker x = string "{{" *> ws *> x <* ws <* string "}}"

-- All combinations allowed:
-- ~foo -- none
-- ~[T]foo
-- ~foo[It]
-- ~foo { Story }
-- ~foo |stage|
momentPattern :: Parser E.MomentPattern
momentPattern = do
  _ <- char '~'
  sc <- optional (brackets term)
  p <- pred
  it <- optional (brackets term)
  st <- ws *> optional (stateMarker nat)
  let st' = fromMaybe 0 st
  ts <- many (ws1 *> term)
  child <- ws *> optional (braces story)
  -- todo: parse stage
  pure $ E.MomentPattern sc it st' (T.Pattern p ts) child

-- [T]foo X
-- [T]foo[It] X
assertion :: Parser E.Assertion
assertion = (E.AssMoment <$> momentPattern) <|> (E.AssObject <$> objectPattern)

actor = user <|> obj <|> mom
  where
    user = E.User <$> brackets term <*> (parens $ Right <$> objectPattern)
    obj = E.QueryObjects <$> objectPattern
    mom = E.QueryMoments 0 <$> momentPattern

operation = (E.Posit <$> posit) <|> (E.Query <$> query)
  where
    posit = char '+' *> assertion
    query = char '?' *> actor

story = commaSep operation

program :: Parser [E.Story]
program = many (ws *> story <* ws <* char '.')

command :: Parser E.Command
command = step <|> choose <|> assert <|> advance <|> exit
  where
    step = (E.Step <$> nat)
    choose = ((string "c") *> (E.Choose <$> (ws1 *> nat ) <*> (many (ws1 *> nat))))
    assert = string "assert" *> ws1 *> (E.Assert <$> nat)
    advance = string "go" *> ws1 *> (E.Advance <$> nat)
    exit = string "exit" *> pure E.Exit

inputFile :: Parser ([E.Story], [E.Command])
inputFile = do
  p <- program
  _ <- ws *> string "---" <* ws
  c <- sepByTrailing (char '.' <* ws) command
  pure (p, c)

test2 = map check
    [ "+[Root]edge 1 2, +[Root]edge 2 3, ?edge A B"
    , "+~[Root]foo[X] 1, +[X]bar 2, ?[player](edge E)" ]
  where
    check x = case unParser story x of
              Right (v, "") -> v
              e -> error (show e)
