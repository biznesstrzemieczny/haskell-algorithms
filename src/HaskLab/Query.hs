module HaskLab.Query where

data StreamKind = KPrimes | KFib | KNat
  deriving (Show, Eq)

data StreamSource
  = StreamTake Int StreamKind
  | StreamTakeWhile Integer StreamKind
  deriving (Show, Eq)

data Aggregation = AggList | AggCount | AggSum | AggMax
  deriving (Show, Eq)

data Predicate
  = PIsPrime
  | PIsPalindrome Integer
  | PModEq Integer Integer
  | PBalanced
  | PNonMono
  deriving (Show, Eq)

data FilterExpr
  = AlwaysTrue
  | Pred Predicate
  | Not FilterExpr
  | And FilterExpr FilterExpr
  | Or FilterExpr FilterExpr
  deriving (Show, Eq)
