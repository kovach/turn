{-# LANGUAGE OverloadedStrings #-}

module Types where

import Data.String
import Control.Monad.State

type Var = String
newtype Pred = Pred String
  deriving (Eq, Ord, Show)
type Sym = String
type Arity = Int
type Id = String
data Literal = LitInt Int | LitSym Sym
  deriving (Eq, Ord)
data Value = ValInt Int | ValSym Sym
  deriving (Show, Eq, Ord)
newtype RawQuery = RawQuery [[String]]
  deriving (Show, Eq, Ord)
data Term -- todo
  = TermVar Var
  | TermPred Pred
  | TermLit Literal
  | TermQuery RawQuery
  deriving (Show, Eq, Ord)
data Atom = Atom Pred [Term]
  deriving (Eq)
data Word = WVar Var | WPred Pred | WPush | WPop
data Pattern = Pattern Pred [Term]
  deriving (Show, Eq, Ord)

valueOfLit (LitInt i) = ValInt i
valueOfLit (LitSym i) = ValSym i

data EpisodeState = Pre | Active | Post | Done
  deriving (Eq, Ord)
data BasicTuple = BasicTuple Pred [Value]
  deriving (Eq, Ord)
data FormTuple = FormTuple Term [Term]
  deriving (Eq, Ord)
data TimeTuple = TimeTuple Term EpisodeState Pred [Term] -- temporal tuple
  deriving (Eq, Ord)
data Tuple = FTuple FormTuple | TTuple TimeTuple
  deriving (Eq, Ord)

newtype Binding = Binding [(Var, Value)]

type Schema = Pred -> [Arity]
type Timestamp = Int
type DB = [(BasicTuple)] -- todo

-- indirection: not sure if IO (or maybe branching?) needed
class Monad m => DBState m where
  fresh  :: m Int
  insert :: BasicTuple -> m ()

data DBStateRec = DBStateRec
  { counter :: Int
  , db :: DB }

type M a = State DBStateRec a

instance Num Literal where
  fromInteger = LitInt . fromIntegral
instance Num Value where
  fromInteger = ValInt . fromIntegral

instance IsString Pred where
  fromString = Pred
instance IsString Literal where
  fromString = LitSym
instance IsString Term where
  fromString = TermLit . LitSym

instance Show BasicTuple where
  show (BasicTuple p ts) = pwrap $ show p <> " " <> unwords (map show ts)
instance Show FormTuple where
  show (FormTuple p ts) = show p <> " " <> unwords (map show ts)
instance Show TimeTuple where
  show (TimeTuple i s p0 ts) = p' <> "[" <> show i <> "] " <> unwords (map show ts)
    where
      p = show p0
      p' = case s of
             Pre -> "!" <> p
             Active -> "~" <> p
             Post -> p <> "!"
             Done -> p <> "."

pwrap x = "(" <> x <> ")"
instance Show Literal where
  show (LitInt i) = show i
  show (LitSym s) = show s
--instance Show Term where
--  show (TermVar v) = v
--  show (TermLit l) = show l
instance Show Atom where
  show (Atom p ts) = "atom@(" <> show p <> " " <> unwords (map show ts) <> ")"
instance Show Binding where
  show (Binding bs) = unwords $
    ["{"]
    <> map (\(k, v) -> k <> ": " <> show v) (reverse bs)
    <> ["}"]
