{-# LANGUAGE OverloadedStrings #-}

module Types where

import Data.String

type Error = String
type Var = String
data Pred = Pred String
          | ExtPred String -- needed?
  deriving (Eq, Ord)

predHasSlash (Pred s) = '/' `elem` s
predHasSlash (ExtPred s) = '/' `elem` s
instance Show Pred where
  show (Pred s) = s
  show (ExtPred s) = "@" <> s

data Phase = Pre | Active | Done | Fact
  deriving (Eq, Show, Ord)

type Sym = String
type Id = String
type Episode = Scope
type Moment = (Episode, Phase)
type Scope = [Id]
data Literal = LitInt Int | LitSym Sym | LitScope Scope -- todo change
  deriving (Eq, Ord)
data Value = ValInt Int | ValSym Sym | ValEpisode Scope | ValMoment Scope Phase
  deriving (Show, Eq, Ord)
data Term
  = TermVar Var
  | TermLit Literal
  | TermPred Pred
  | TermPosPred Pred
  | TermQuery [Term]
  | TermFn Sym [Term]
  deriving (Show, Eq, Ord)

valueOfLit (LitInt i) = ValInt i
valueOfLit (LitSym i) = ValSym i
valueOfLit (LitScope i) = ValEpisode i

data BasicTuple = BasicTuple Pred [Value]
  deriving (Eq, Ord)

tuplePred (BasicTuple p _) = p

data Pattern = Pattern Pred [Term]
  deriving (Show, Eq, Ord)

patternPred (Pattern p _)  = p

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

instance PP Phase where
  pp Pre = "<"
  pp Active = "~"
  pp Done = ">"
  pp Fact = "."

instance PP Pred where
  pp (Pred p) = p
  pp (ExtPred p) = "@" <> p

instance PP Value where
  pp (ValInt i) = show i
  pp (ValSym i) = "'" <> i
  pp (ValEpisode i) = show i
  pp (ValMoment s i) = pp i <> pp (ValEpisode s)

instance PP BasicTuple where
  pp (BasicTuple p vs) = pwrap $ unwords $ pp p : map pp vs

rootScopeTerm = TermLit (LitScope [])
