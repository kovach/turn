{-# LANGUAGE OverloadedStrings #-}

module Types where

import Data.String
import Data.List

(.>) = flip (.)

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
  | LitSym Sym | LitScope Scope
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

litOfValue (ValBool i) = LitBool i
litOfValue (ValInt i) = LitInt i
litOfValue (ValMin i) = LitMin i
litOfValue (ValSym i) = LitSym i
litOfValue (ValEpisode i) = LitScope i

data Core = Core Pred [Value]
  deriving (Show, Eq, Ord)

data Tuple = Tuple { core :: Core, weight :: Value }
  deriving (Show, Eq, Ord)

boolean :: Core -> Tuple
boolean c = Tuple c (ValBool True)

--data BasicTuple = BasicTuple Pred [Value]
--  deriving (Eq, Ord)

type Timestamp = Int
fakeTimestamp :: Timestamp
fakeTimestamp = -1

tuplePred (Tuple (Core p _) _) = p
tuplePred (Tuple (Core p _) _) = p
corePred (Core p _) = p

data CorePattern = CorePattern Pred [Term]
  deriving (Show, Eq, Ord)

data Pattern = Pattern CorePattern Term
  deriving (Show, Eq, Ord)

patternPred (Pattern (CorePattern p _) _)  = p

rootScopeTerm = TermLit (LitScope [])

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
  _ <> _ = error "todo"

valMul (ValInt i) (ValInt j) = ValMin (i*j)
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

instance PP Int where
  pp  = show

instance PP Literal where
  pp = pp . valueOfLit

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
