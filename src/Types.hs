{-# LANGUAGE OverloadedStrings #-}

module Types where

import Data.String
import Data.List
import Control.Monad (foldM, mzero)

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

data Literal
  = LitBool Bool | LitInt Int | LitMin Int
  | LitSym Sym
  | LitScope Scope
  | LitMoment Scope Phase
  deriving (Show, Eq, Ord)

data Value = ValInt Int
           | ValMin Int
           | ValBool Bool
           -- | ValLast Value
           -- | ValMin Value
           | ValSym Sym | ValEpisode Scope | ValMoment Scope Phase
  deriving (Show, Eq, Ord)

data Term
  = TermVar Var
  | TermLit Literal
  | TermPred Pred
  | TermPosPred Pred
  | TermQuery [Term]
  | TermFn Sym [Term]
  deriving (Show, Eq, Ord)

-- TODO embed lit in value
valueOfLit (LitInt i) = ValInt i
valueOfLit (LitBool i) = ValBool i
valueOfLit (LitMin i) = ValMin i
valueOfLit (LitSym i) = ValSym i
valueOfLit (LitScope i) = ValEpisode i
valueOfLit (LitMoment i p) = ValMoment i p

litOfValue (ValBool i) = LitBool i
litOfValue (ValInt i) = LitInt i
litOfValue (ValMin i) = LitMin i
litOfValue (ValSym i) = LitSym i
litOfValue (ValEpisode i) = LitScope i
litOfValue (ValMoment i p) = LitMoment i p
litOfValue e = error $ show e

data Core = Core Pred [Value]
  deriving (Show, Eq, Ord)

data Tuple = Tuple { core :: Core, weight :: Value }
  deriving (Show, Eq, Ord)

type Timestamp = Int

data CorePattern = CorePattern Pred [Term]
  deriving (Show, Eq, Ord)

data Pattern = Pattern CorePattern Term
  deriving (Show, Eq, Ord)

blank :: Term
blank = TermVar "_"

boolean :: Core -> Tuple
boolean c = Tuple c (ValBool True)

fakeTimestamp :: Timestamp
fakeTimestamp = -1

tuplePred (Tuple (Core p _) _) = p
tuplePred (Tuple (Core p _) _) = p
corePred (Core p _) = p

patternPred (Pattern (CorePattern p _) _)  = p

rootScopeTerm = TermLit (LitScope [])

scopeLE :: Scope -> Scope -> Bool
scopeLE = isSuffixOf

maxScope :: Scope -> Scope -> Maybe Scope
maxScope s t | scopeLE s t = Just t
maxScope s t | scopeLE t s = Just s
maxScope _ _ = Nothing

maximumScope :: [Scope] -> Maybe Scope
maximumScope [] = Just []
maximumScope x = foldM1 maxScope x

instance Num Literal where
  fromInteger = LitInt . fromIntegral
instance Num Value where
  fromInteger = ValInt . fromIntegral
  a+b = a<>b
  a*b = valMul a b
instance Num Term where
  fromInteger = TermLit . fromIntegral

instance Semigroup Value where
  (ValInt i) <> (ValInt j) = ValInt (i+j)
  (ValMin i) <> (ValMin j) = ValMin (min i j)
  (ValBool i) <> (ValBool j) = ValBool (i || j)
  a <> b = error $ "todo: " <> show a <> ", " <> show b

valMul (ValInt i) (ValInt j) = ValInt (i*j)
valMul (ValMin i) (ValMin j) = ValMin (i+j)

instance IsString Pred where
  fromString = Pred
instance IsString Literal where
  fromString = LitSym
instance IsString Term where
  fromString = TermLit . LitSym

pwrap x = "(" <> x <> ")"

-- instance Show Tuple where
--   show (Tuple p ts) = pwrap $ show p <> " " <> unwords (map show ts)

class PP a where
  pp :: a -> String

instance PP Int where pp = show

instance PP Literal where pp = pp . valueOfLit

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
  pp (ValMin i) = "%" <> show i
  pp (ValSym i) = "'" <> i
  pp (ValEpisode i) = show i
  pp (ValMoment s i) = pp i <> pp (ValEpisode s)

instance PP Tuple where
  pp (Tuple (Core p vs) w) = (pwrap $ unwords $ pp p : map pp vs) <> ":" <> show w

instance (PP a, PP b) => PP (a, b) where
  pp (a,b) = "(" <> pp a <> ", " <> pp b <> ")"

instance PP Term where
  pp (TermVar v) = v
  pp (TermLit l) = pp l
  pp (TermPred p) = pp p
  pp (TermPosPred p) = "+" <> pp p
  pp (TermQuery ts) = pwrap $ concatMap pp ts
  pp (TermFn x ts) = x <> pwrap (intercalate "," $ map pp ts)

instance PP [Term] where pp = unwords . map pp

instance PP CorePattern where
  pp (CorePattern p ts) = intercalate " " (pp p : map pp ts)

-- Utilities --
(.>) = flip (.)

foldM1 _ [] = mzero
foldM1 f (x : xs) = foldM f x xs
--
