module Parse where

import Prelude hiding (Word, lex)
import Control.Monad.State
import Control.Monad.Writer (WriterT, runWriterT, tell)
import Control.Monad.Except
import Data.Char
import Data.Function ((&))
import Data.List
import Text.Read (readMaybe)

type Var = String
type Sym = String
type Pred = String
data Literal = LitInt Int | LitSym Sym
pwrap x = "(" <> x <> ")"

data Tuple = Tuple String [Literal]
type Arity = Int
type Schema = Pred -> [Arity]
data Term = TermVar Var
  deriving (Eq, Show)
data Atom = Atom Pred [Term]
  deriving (Eq)
instance Show Atom where
  show (Atom p ts) = "atom@(" <> show p <> " " <> unwords (map show ts) <> ")"
data Word = WVar Var | WPred Pred | WPush | WPop | WHole

holeString = "_"

split delim s = (takeWhile (/= delim) s, drop 1 $ dropWhile (/= delim) s)

parseLit s =
  case readMaybe s of
    Just i -> LitInt i
    _ -> LitSym s

parseTuple s =
  case words s of
  (p : ts) -> Tuple p (map parseLit ts)
  _ -> error "attempt to parseTuple of empty string"

parseSchema s =
  words s
  & map (split '/')
  & map (\(a,b) -> (a, read b))

toSchema :: [(Pred, Arity)] -> Schema
toSchema m =
  let
    agg [] = []
    agg ((k,v) : xs) =
      let (matching, rest) = partition ((== k) . fst) xs
       in (k, v : map snd matching) : agg rest

    m' = agg m in
  \k -> case lookup k m' of
    Just v -> v
    Nothing ->
      if '/' `elem` k then [2] else [1]

parseDb :: String -> (Schema, [Tuple])
parseDb s =
    let (s1, s2) = split '.' s
        schema = toSchema $ parseSchema s1
        tuples1 = filter ((> 0) . length) (lines s2)
        db = map parseTuple tuples1
    in (schema, db)
  where

parseTuples = map parseTuple . lines

data Temp
  -- a partially applied atom with `Arity` missing arguments. vars are in reverse order
  = TempAtom Pred [Var] Arity
  | TempVar Var -- a variable
  | TempHole
  | Temps [Temp] | Push | Pop
  deriving (Eq)

instance Show Temp where
  show (TempVar v) = v
  show (TempHole) = holeString
  show (TempAtom p vs a) = pwrap (show p <> " " <> unwords (map show (reverse vs))) <> "/" <> show a
  show (Temps ts) = "[" <> intercalate " | " (map show ts) <> "]"
  show Push = "push"
  show Pop = "pop"

type M a = ExceptT String (WriterT [Atom] (StateT Int [])) a

fresh' :: (MonadState Int m) => m Var
fresh' = do
  s <- get
  modify (+1)
  pure $ show s

fresh :: (MonadState Int m) => String -> m Var
fresh str = do
  s <- get
  modify (+1)
  pure $ str <> show s

-- reverse, but also deal with holes
-- each hole rotates the topmost parameter to the end
fixVars :: [Var] -> [Var]
fixVars x = fix x'
  where
    x' = reverse x

    -- this is not obviously correct (or is it incorrect?)
    fix [] = []
    fix ("_" : vs) = rotate (fix vs)
    fix (v : vs) = v : fix vs

    rotate [] = []
    rotate z = last z : init z

finish :: Pred -> [Var] -> M ()
finish p vs = tell [Atom p (map TermVar $ fixVars vs)]

type Stack a = [a]

-- Parse state. left side: progress, right side: input sentence.
type St = (Stack Temp, Stack Temp)

step :: St -> M St

-- [nondeterminism in lexicon]
--   We handle words that have multiple possible arities here.
step (l, Temps ts : r) = do
  t <- lift $ lift $ lift $ ts
  pure (l, t : r)

-- [reduction step]
--   If top of input is nullary, yield the finished atom
step (l, TempAtom p vs 0 : r) = finish p vs >> pure (l, r)

-- [join step]
--   NB regarding next four cases:
--   when we apply a TempAtom `t` to something, its arity decreases.
--     If it becomes zero, we need to finish it.
--     If it becomes one, we might need to join it with the next lower item on the stack.
--   Either case is handled (at the next call to step) by putting `t` at the top of the right side.

-- If both tops are partial atoms and at least one is unary,
--   bind the unary one to a fresh var `v` and finish it; also bind the other to `v`.
step (TempAtom p ps 1 : l, TempAtom q qs arity : r) = do
  v <- fresh'
  finish p (v : ps)
  pure (l, TempAtom q (v : qs) (arity - 1) : r)
-- swap and apply the first case
step (x1@(TempAtom _ _ _) : l, x2@(TempAtom _ _ 1) : r) = pure (x2 : l, x1 : r)

-- If one top is var and other is atom, bind the var.
-- Vars behave like unary predicates.
step (TempVar v : l, TempAtom p vs a : r) =
  pure (l, TempAtom p (v : vs) (a - 1) : r)
step (TempAtom p vs a : l,  TempVar v : r) =
  pure (l, TempAtom p (v : vs) (a - 1) : r)

step (TempAtom p vs a : l,  TempHole : r) =
  pure (l, TempAtom p (holeString : vs) a : r)
step (TempHole : l, TempAtom p vs a : r) =
  pure (l, TempAtom p (holeString : vs) a : r)

-- [paren handling]
step (l, Push : r) = pure (Push : l, r)
step (x : Push : l, Pop : r) = pure (l, x : r)
step s@(_, Pop : _) = throwError $ "mismatched ')':\n" <> show s

-- [push step]
--   Otherwise, push the next word to the stack
step (l, w@(TempVar {}) : r) = pure (w : l, r)
step (l, w@(TempAtom {}) : r) = pure (w : l, r)
step (l, w@(TempHole {}) : r) = pure (w : l, r)

-- [done]
step (s, []) = pure (s, [])

load :: Schema -> Word -> Temp
load _ (WVar v) = TempVar v
load _ WPush = Push
load _ WPop = Pop
load s (WPred p) = Temps [ TempAtom p [] ar | ar <- s p ]
load _ WHole = TempHole

wrap :: (Eq a, Monad m) => (a -> m a) -> a -> m (Maybe a)
wrap f x = do
  x' <- f x
  pure $ if x == x' then Nothing else Just x'

type ParseResult = (Maybe String, [Atom])

run1 :: Schema -> [Word] -> [ParseResult]
run1 s ws = map (check . fst) $ flip runStateT 0 $ runWriterT $ runExceptT $ do
    out <- iter (wrap step) ([], map (load s) ws)
    let out' = last out
    case out' of
      ([], []) -> pure ()
      _ -> throwError $ "bad parse. temp term remaining: " <> show out'
    pure ()
  where
    check (Left err, atoms) = (Just err, atoms)
    check (_, atoms) = (Nothing, atoms)

iter :: Monad m => (a -> m (Maybe a)) -> a -> m [a]
iter f v = do
  v' <- f v
  case v' of
    Nothing -> pure [v]
    Just v'' -> do
      r <- iter f v''
      pure (v : r)

run2 :: Schema -> String -> [ParseResult]
run2 s = run1 s . map tokenize . lex

lex :: String -> [String]
lex = words . concatMap go
  where
    -- todo
    go '(' = " ( "
    go ')' = " ) "
    go c = [c]

tokenize :: String -> Word
tokenize "(" = WPush
tokenize ")" = WPop
tokenize "_" = WHole
tokenize s@(x : _) | isUpper x = WVar s
tokenize s@('?' : _) = WVar s
tokenize s@(_ : _) = WPred s
tokenize [] = error "empty word"

sch1 :: Schema
sch1 = toSchema
  [ ("on", 2), ("with", 2)
  , ("sees", 3)
  , ("cat", 1), ("shelf", 1), ("telescope", 1)
  , ("location", 2)
  , ("range", 3)
  ]

test = run2 sch1

eg1 = "cat on shelf"
eg1' = "on cat shelf"
eg2 = "cat on shelf shelf on cat"
eg3 = "cat sees cat with telescope" -- surprising?
eg5 = "cat cat cat cat"
eg6 = "cat X X on Y"
eg6' = "cat ?x ?x on Y"
eg7 = "X cat on X Y"

bad1 = "cat on" -- bad, incomplete
bad2 = "on on" -- bad, incomplete

-- confusing examples
conf1 = "on on cat cat"  -- a cat is on something that is on a cat
conf1' = "on cat on cat" -- a cat is on something that is on a cat
conf2 = "X Y on" -- Y is on X

tests =
  []
  -- [eg1, eg1', eg2, eg3, eg5, eg6, eg6', eg7, bad1, bad2, conf1, conf1', conf2]
  <> ["(cat on) cat"]

ptest t = do
  let q = test t
  putStrLn $ show t <> ":"
  mapM_ printParseResult q

printParseResult (Just e, _) = putStrLn $ e <> "\n"
printParseResult (Nothing, q) = putStrLn $ unlines (map show q)

chk1 = mapM_ ptest tests

testFromFile = do
  f <- readFile "catparse"
  mapM_ ptest $ filter ((> 0) . length) $ lines f

--tst q db = do
--    case filter (isNothing . fst) parses of
--      [(_, query)] -> do
--        let
--          pattern = map toPattern query
--          result = joins db' pattern
--        putStrLn $ q <> ": " <> show query
--        mapM_ print result
--        putStrLn ""
--      [] -> putStrLn $ "no parse. errors:\n" <>
--        (unlines $ mapMaybe fst parses)
--      qs -> putStrLn $ "ambiguous parse: " <> show qs
--  where
--    parses = run2 arities q
--    (arities, db') = parseDb db

--chk q = do
--  db <- readFile "db"
--  tst q db
