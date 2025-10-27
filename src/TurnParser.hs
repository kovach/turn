module TurnParser where

import Prelude hiding (pred)
import Data.Maybe

import ParserCombinator
import qualified Types as T
import qualified Core as C
import qualified Turn as E
import qualified Binding as B
import qualified Derive as D

pred :: Parser T.Pred
pred = scoped <|> p <|> ext
  where
    p = T.Pred <$> predicate
    ext = char '@' *> (T.ExtPred <$> predicate)
    scoped = T.ScopedPred <$> predicate <*> (char '.' *> predicate)

-- X | pred
term :: Parser T.Term
term = v <|> fn <|> pp <|> lit <|> tq <|> p
  where
    v = (T.TermVar <$> variable)
    p = (T.TermPred <$> pred)
    pp = (T.TermPosPred <$> (char '+' *>pred))
    tq = parens $ T.TermQuery <$> query
    lit = T.TermLit . T.litOfValue <$> value
    fn = T.TermFn <$> (char '@' *> identifier <* char '(') <*> (commaSep term <* char ')')
    --n = (T.TermLit . T.LitInt <$> nat)
    --sym = char '\'' *> (T.TermLit . T.LitSym <$> identifier)

value :: Parser T.Value
value = i <|> mi <|> sym
  where
    i = T.ValInt <$> nat
    mi = char '%' *> (T.ValMin <$> nat)
    sym = char '\'' *> (T.ValSym <$> identifier)

-- pred X Y
corePattern :: Parser T.CorePattern
corePattern = T.CorePattern <$> pred <*> (many (ws1 *> term))

corePatterns :: Parser [T.CorePattern]
corePatterns = commaSep corePattern

pattern :: Parser T.Pattern
pattern = general <|> bool
  where
    general = T.Pattern <$> corePattern <*> (ws *> string "->" *> ws *> term)
    bool = T.Pattern <$> corePattern <*> (pure (T.TermLit (T.LitBool True)))

patterns :: Parser [T.Pattern]
patterns = commaSep pattern

query :: Parser E.Query
query = sepBy ws1 term

query1 :: Parser E.Query
query1 = sepBy1 ws1 term

ioExpr :: Parser E.IOExpr
ioExpr = do
    left <- commaSep query
    right <- fromMaybe [] <$> (optional $ (ws <* string "->" <* ws) *> commaSep1 query)
    pure $ E.IOExpr left right

phase :: Parser T.Phase
phase = (char '<' *> pure T.Pre) <|>
        (char '~' *> pure T.Active) <|>
        (char '>' *> pure T.Done)

-- ~foo -- all parts optional
-- ~[scope]foo[it] |stage| { story }
momentPattern :: Bool -> Parser E.ScopedPattern
momentPattern isPosit = do
  mmark <- optional phase
  let defaultMark = if isPosit then T.Pre else T.Fact
  let mark = fromMaybe defaultMark mmark
  sc <- optional (brackets term)
  p <- pred
  it <- optional (brackets term)
  ts <- many (ws1 *> term)
  pure $ E.ScopedPattern sc it mark (T.CorePattern p ts)

-- [T]foo[It] X
stmt :: Parser E.S
stmt =  posit <|> single <|> choose <|> sub <|> stop <|> (E.Query <$> query1)
  where
    single = E.SingleQuery <$> momentPattern False <*> (ws *> optional (braces story))
    posit = E.Posit <$> (char '+' *> momentPattern True) <*> (ws *> optional (braces ioExpr))
    choose = char '?' *> (E.Choose' <$> (fromMaybe (T.TermLit (T.LitScope [])) <$>
                             optional (brackets term))
                          <*> parens story)
    sub = E.Sub <$> parens story
    stop = E.Stop <$> (string "@stop" *> ws *> optional term)

story = commaSep' stmt
story1 = commaSep1' stmt

sad :: Parser String
sad = brackets $ many $ charMatch "sad-def-char" (/= ']')

rule :: Parser D.Rule
rule = D.Rule <$>
  (ws *> patterns) <*>
  (ws *> (string "--" *> many (char '-')) *> ws *>
    patterns)

rules = many (ws *> rule <* ws <* char '.') <* ws

program :: Parser [E.Definition]
program = many (ws *> (a <|> b) <* ws <* char '.')
  where
    a = E.StoryDef <$> story1
    b = E.SADDef <$> (brackets rules)

binding :: Parser B.Binding
binding = B.ofList <$> (brackets $ sepBy ws1 ((,) <$> variable <* (ws *> char ':' <* ws) <*> value))

command :: Parser C.Command
command = step <|> choose <|> assert <|> advance <|> exit
  where
    step = (C.Step <$> nat)
    --choose = ((string "c") *> (C.Choose <$> (ws1 *> nat ) <*> (many (ws1 *> nat))))
    choose = C.Choose <$> (string "opt" *> ws1 *> nat) <*> (ws1 *> sepBy ws binding)
    assert = string "assert" *> ws1 *> (C.Assert <$> nat)
    advance = string "go" *> ws1 *> (C.Advance <$> nat)
    exit = string "exit" *> pure C.Exit

inputFile :: Parser ([E.Definition], [C.Command])
inputFile = do
  p <- program
  _ <- ws *> string "---" <* ws
  c <- sepByTrailing (char '.' *> ws) command
  pure (p, c)

parseFile p fn = do
  f <- readFile fn
  pure $ assertParse p f
