module HaskLab.Query
  ( StreamKind(..)
  , StreamSource(..)
  , Predicate(..)
  , FilterExpr(..)
  , Aggregation(..)
  , Query(..)
  , QueryResult(..)
  , Command(..)
  , parseCommand
  , parseRpn
  , compileFilter
  , evalQuery
  ) where

import qualified Data.List as L
import Text.Read (readMaybe)
import HaskLab.Audit
import HaskLab.Engine (primes, fibonacci, isPrime, isPalindromeBase, balanced, nonmono)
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

parseRpn :: [String] -> [FilterExpr] -> Either String FilterExpr
parseRpn [] [res] = Right res
parseRpn [] [] = Right AlwaysTrue
parseRpn [] _ = Left "Invalid RPN expression (wrong number of operators or operands)."
parseRpn ("NOT" : ts) (a : st) = parseRpn ts (Not a : st)
parseRpn ("AND" : ts) (b : a : st) = parseRpn ts (And a b : st)
parseRpn ("OR" : ts) (b : a : st) = parseRpn ts (Or a b : st)
parseRpn (op : _) _ | op `elem` ["NOT", "AND", "OR"] =
  Left ("Invalid RPN expression (not enough arguments for operator " ++ op ++ ").")
parseRpn (tok : ts) st = parseAtom tok ts st

parseAtom :: String -> [String] -> [FilterExpr] -> Either String FilterExpr
parseAtom "prime" ts st = parseRpn ts (Pred PIsPrime : st)
parseAtom "balanced" ts st = parseRpn ts (Pred PBalanced : st)
parseAtom "nonmono" ts st = parseRpn ts (Pred PNonMono : st)
parseAtom "palindrome" (bStr : ts) st = do
  b <- parseInteger bStr
  if b < 2
    then Left ("Palindrome base must be at least 2: " ++ bStr)
    else parseRpn ts (Pred (PIsPalindrome b) : st)
parseAtom "mod" (mStr : rStr : ts) st = do
  m <- parseInteger mStr
  r <- parseInteger rStr
  if m <= 0
    then Left ("Modulus must be positive: " ++ mStr)
    else parseRpn ts (Pred (PModEq m r) : st)
parseAtom tok _ _ = Left ("Unknown token or missing arguments: " ++ tok)

parsePositive :: String -> Either String Integer
parsePositive s = do
  n <- parseInteger s
  if n < 1
    then Left ("Expected a positive integer: " ++ s)
    else Right n

parseAggregation :: String -> Either String Aggregation
parseAggregation "list" = Right AggList
parseAggregation "count" = Right AggCount
parseAggregation "sum" = Right AggSum
parseAggregation "max" = Right AggMax
parseAggregation s = Left ("Unknown command: " ++ s)

parseCommand :: String -> Either String Command
parseCommand line = case words line of
  [] -> Left "Empty command. Type :help for the list of commands."
  [":quit"] -> Right CmdQuit
  [":help"] -> Right CmdHelp
  [":trace", "on"] -> Right (CmdTrace True)
  [":trace", "off"] -> Right (CmdTrace False)
  (":trace" : _) -> Left "Usage: :trace on | :trace off"
  ["analyze", nStr] -> CmdAnalyze <$> parsePositive nStr
  ("analyze" : _) -> Left "Usage: analyze <n>"
  ["pythagorean", nStr] -> CmdPythagorean <$> parsePositive nStr
  ("pythagorean" : _) -> Left "Usage: pythagorean <n>"
  (aggStr : rest) -> do
    agg <- parseAggregation aggStr
    (src, rpnTokens) <- parseSource rest
    flt <- parseRpn rpnTokens []
    return (CmdQuery (Query agg src flt))

instance Reportable QueryResult where
  toReport (ResList xs) = show xs
  toReport (ResCount n) = show n
  toReport (ResSum s) = show s
  toReport (ResMax (Just m)) = show m
  toReport (ResMax Nothing) = "none (empty result)"

compilePred :: Predicate -> (Integer -> Bool)
compilePred PIsPrime = isPrime
compilePred (PIsPalindrome b) = isPalindromeBase b
compilePred (PModEq m r) = \n -> n `mod` m == r
compilePred PBalanced = balanced
compilePred PNonMono = nonmono

compileFilter :: FilterExpr -> (Integer -> Bool)
compileFilter AlwaysTrue = const True
compileFilter (Pred p) = compilePred p
compileFilter (Not e) = not . compileFilter e
compileFilter (And a b) = let fa = compileFilter a; fb = compileFilter b in \x -> fa x && fb x
compileFilter (Or a b) = let fa = compileFilter a; fb = compileFilter b in \x -> fa x || fb x

streamOf :: StreamKind -> [Integer]
streamOf KPrimes = primes
streamOf KFib = fibonacci
streamOf KNat = [1 ..]

selectElems :: StreamSource -> (Integer -> Bool) -> [Integer]
selectElems (StreamTake k sk) p = take k (filter p (streamOf sk))
selectElems (StreamTakeWhile lim sk) p = filter p (takeWhile (<= lim) (streamOf sk))

aggregate :: Aggregation -> [Integer] -> QueryResult
aggregate AggList xs = ResList xs
aggregate AggCount xs = ResCount (L.foldl' (\acc _ -> acc + 1) 0 xs)
aggregate AggSum xs = ResSum (L.foldl' (+) 0 xs)
aggregate AggMax xs = case xs of
  [] -> ResMax Nothing
  (y : ys) -> ResMax (Just (L.foldl' max y ys))

evalQuery :: Query -> Audit QueryResult
evalQuery (Query agg src flt) = do
  tellAudit ("Source: " ++ show src)
  tellAudit ("RPN filter: " ++ show flt)
  let p = compileFilter flt
  return (aggregate agg (selectElems src p))
