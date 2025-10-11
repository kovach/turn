{-# LANGUAGE OverloadedStrings #-}
module Parse where

import Prelude hiding (Word, lex)
import Control.Monad.State
import Control.Monad.Writer (WriterT, runWriterT, tell)
import Control.Monad.Except
import Data.Char
import Data.Function ((&))
import Data.List
import Text.Read (readMaybe)

import Types (Pred(..), predHasSlash)

type Var = String
type Sym = String
--type Pred = String
data Literal = LitInt Int | LitSym Sym
pwrap x = "(" <> x <> ")"

data Tuple = Tuple String [Literal]
type Arity = Int
type Schema = Pred -> [Arity]
data Term a = Term a | TermVar Var
  deriving (Eq, Show)
data Atom a = Atom Pred [Term a]
  deriving (Eq)
instance Show a => Show (Atom a) where
  show (Atom p ts) = "atom@(" <> show p <> " " <> unwords (map show ts) <> ")"
data Word a = WTerm (Term a) | WPred Pred | WPush | WPop | WHole

data Temp a
  -- a partially applied atom with `Arity` missing arguments. vars are in reverse order
  = TempAtom Pred [Term a] Arity
  | TempTerm (Term a) -- a variable
  | TempHole
  | Temps [Temp a] | Push | Pop
  deriving (Eq)

hole = TermVar "_"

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
  & map (\(a,b) -> (Pred a, read b))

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
      if predHasSlash k then [2] else [1]

parseDb :: String -> (Schema, [Tuple])
parseDb s =
    let (s1, s2) = split '.' s
        schema = toSchema $ parseSchema s1
        tuples1 = filter ((> 0) . length) (lines s2)
        db = map parseTuple tuples1
    in (schema, db)
  where

parseTuples = map parseTuple . lines

instance Show a => Show (Temp a) where
  show (TempTerm v) = show v
  show (TempHole) = "_"
  show (TempAtom p vs a) = pwrap (show p <> " " <> unwords (map show (reverse vs))) <> "/" <> show a
  show (Temps ts) = "[" <> intercalate " | " (map show ts) <> "]"
  show Push = "push"
  show Pop = "pop"

type M b a = ExceptT String (WriterT [Atom b] (StateT Int [])) a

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
fixVars :: [Term a] -> [Term a]
fixVars x = fix x'
  where
    x' = reverse x

    -- this is not obviously correct (or is it incorrect?)
    fix [] = []
    fix (TermVar "_" : vs) = rotate (fix vs)
    fix (v : vs) = v : fix vs

    rotate [] = []
    rotate z = last z : init z

finish :: Pred -> [Term a] -> M a ()
finish p vs = tell [Atom p (fixVars vs)]
--finish p vs = tell [Atom p (map TermVar $ fixVars vs)]

type Stack a = [a]

-- Parse state. left side: progress, right side: input sentence.
type St a = (Stack (Temp a), Stack (Temp a))

step :: (Eq a, Show a) => St a -> M a (St a)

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
  v <- TermVar <$> fresh'
  finish p (v : ps)
  pure (l, TempAtom q (v : qs) (arity - 1) : r)
-- swap and apply the first case
step (x1@(TempAtom _ _ _) : l, x2@(TempAtom _ _ 1) : r) = pure (x2 : l, x1 : r)

-- If one top is var and other is atom, bind the var.
-- Vars behave like unary predicates.
step (TempTerm v : l, TempAtom p vs a : r) =
  pure (l, TempAtom p (v : vs) (a - 1) : r)
step (TempAtom p vs a : l,  TempTerm v : r) =
  pure (l, TempAtom p (v : vs) (a - 1) : r)

step (TempAtom p vs a : l,  TempHole : r) =
  pure (l, TempAtom p (hole : vs) a : r)
step (TempHole : l, TempAtom p vs a : r) =
  pure (l, TempAtom p (hole : vs) a : r)

-- [paren handling]
step (l, Push : r) = pure (Push : l, r)
step (x : Push : l, Pop : r) = pure (l, x : r)
step s@(_, Pop : _) = throwError $ "mismatched ')':\n" <> show s

-- [push step]
--   Otherwise, push the next word to the stack
step (l, w@(TempTerm {}) : r) = pure (w : l, r)
step (l, w@(TempAtom {}) : r) = pure (w : l, r)
step (l, w@(TempHole {}) : r) = pure (w : l, r)

-- [done]
step (s, []) = pure (s, [])

load :: Schema -> Word a -> Temp a
load _ (WTerm v) = TempTerm v
load _ WPush = Push
load _ WPop = Pop
load s (WPred p) = Temps [ TempAtom p [] ar | ar <- s p ]
load _ WHole = TempHole

wrap :: (Eq a, Monad m) => (a -> m a) -> a -> m (Maybe a)
wrap f x = do
  x' <- f x
  pure $ if x == x' then Nothing else Just x'

data ParseResult a
  = Error String [Atom a]
  | Success0 [Atom a]
  | Success1 [Atom a] (Temp a)
  deriving (Show)

run1 :: (Eq a, Show a) => Schema -> [Word a] -> [ParseResult a]
run1 s ws = map (check) $ flip runStateT 0 $ runWriterT $ runExceptT $ do
    out <- iter (wrap step) ([], map (load s) ws)
    let out' = last out
    case out' of
      ([], []) -> pure Nothing
      ([t], []) -> pure $ Just t
      _ -> throwError $ "bad parse. temp term remaining: " <> show out'
  where
    check ((Left err, atoms), _) = Error err atoms
    check ((Right Nothing, atoms), _) = Success0 atoms
    check ((Right (Just t), atoms), _) = Success1 atoms t

iter :: Monad m => (a -> m (Maybe a)) -> a -> m [a]
iter f v = do
  v' <- f v
  case v' of
    Nothing -> pure [v]
    Just v'' -> do
      r <- iter f v''
      pure (v : r)

run2 :: Schema -> String -> [ParseResult Var]
run2 s = run1 s . map tokenize . lex

lex :: String -> [String]
lex = words . concatMap go
  where
    -- todo
    go '(' = " ( "
    go ')' = " ) "
    go c = [c]

tokenize :: String -> Word Var
tokenize "(" = WPush
tokenize ")" = WPop
tokenize "_" = WHole
tokenize s@(x : _) | isUpper x = WTerm (TermVar s)
tokenize s@('?' : _) = WTerm (TermVar s)
tokenize s@(_ : _) = WPred (Pred s)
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

printParseResult (Error e _) = putStrLn $ e <> "\n"
printParseResult (Success0 q) = putStrLn $ unlines (map show q)
printParseResult (Success1 q t) = putStrLn $ show t <> "\n" <> unlines (map show q)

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
