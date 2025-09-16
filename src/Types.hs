{-# LANGUAGE OverloadedStrings #-}

module Types where

import Data.String

type Error = String
type Var = String
newtype Pred = Pred String
  deriving (Eq, Ord, Show)
type Sym = String
type Id = String
type Scope = [Id]
type Stage = Int
data Literal = LitInt Int | LitSym Sym | LitScope Scope
  deriving (Eq, Ord)
data Value = ValInt Int | ValSym Sym | ValScope Scope
  deriving (Show, Eq, Ord)
data Term
  = TermVar Var
  | TermPred Pred
  | TermQuery [Term]
  | TermLit Literal
  deriving (Show, Eq, Ord)
data Pattern = Pattern Pred [Term]
  deriving (Show, Eq, Ord)

valueOfLit (LitInt i) = ValInt i
valueOfLit (LitSym i) = ValSym i
valueOfLit (LitScope i) = ValScope i

data EpisodeState = Pre | Active | Post | Done
  deriving (Eq, Ord)
data BasicTuple = BasicTuple Pred [Value]
  deriving (Eq, Ord)

type Timestamp = Int
instance Num Literal where
  fromInteger = LitInt . fromIntegral
instance Num Value where
  fromInteger = ValInt . fromIntegral
instance Num Term where
  fromInteger = TermLit . fromIntegral

instance IsString Pred where
  fromString = Pred
instance IsString Literal where
  fromString = LitSym
instance IsString Term where
  fromString = TermLit . LitSym

pwrap x = "(" <> x <> ")"

instance Show BasicTuple where
  show (BasicTuple p ts) = pwrap $ show p <> " " <> unwords (map show ts)

instance Show Literal where
  show (LitInt i) = show i
  show (LitSym s) = show s
  show (LitScope s) = show s

class PP a where
  pp :: a -> String

instance PP Pred where
  pp (Pred p) = p
instance PP Value where
  pp (ValInt i) = show i
  pp (ValSym i) = "'" <> i
  pp (ValScope i) = "scope@" <> show i
instance PP BasicTuple where
  pp (BasicTuple p vs) = pwrap $ unwords $ pp p : map pp vs
