module HaskLab.Query where
import Text.Read (readMaybe)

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

data Query = Query Aggregation StreamSource FilterExpr
  deriving (Show, Eq)

data QueryResult
  = ResList [Integer]
  | ResCount Integer
  | ResSum Integer
  | ResMax (Maybe Integer)
  deriving (Show, Eq)

data Command
  = CmdQuery Query
  | CmdAnalyze Integer
  | CmdPythagorean Integer
  | CmdTrace Bool
  | CmdHelp
  | CmdQuit
  deriving (Show, Eq)

parseInteger :: String -> Either String Integer
parseInteger s = case readMaybe s of
  Just n -> Right n
  Nothing -> Left ("Invalid integer: " ++ s)

parseNonNegInt :: String -> Either String Int
parseNonNegInt s = do
  n <- parseInteger s
  if n < 0 || n > toInteger (maxBound :: Int)
    then Left ("Expected a non-negative Int: " ++ s)
    else Right (fromInteger n)

parseStreamKind :: String -> Either String StreamKind
parseStreamKind "primes" = Right KPrimes
parseStreamKind "fib" = Right KFib
parseStreamKind "nat" = Right KNat
parseStreamKind s = Left ("Unknown stream: " ++ s)

parseSource :: [String] -> Either String (StreamSource, [String])
parseSource ("take" : kStr : sStr : rest) = do
  k <- parseNonNegInt kStr
  sk <- parseStreamKind sStr
  return (StreamTake k sk, rest)
parseSource ("upto" : limStr : sStr : rest) = do
  lim <- parseInteger limStr
  sk <- parseStreamKind sStr
  return (StreamTakeWhile lim sk, rest)
parseSource _ = Left "Usage: <list|count|sum|max> <take k s | upto lim s> [RPN]"
