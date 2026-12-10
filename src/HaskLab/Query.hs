-- bez tego [1 ..] zostaje w pamieci
{-# OPTIONS_GHC -fno-full-laziness #-}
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

-- rodzaj strumienia
data StreamKind = KPrimes | KFib | KNat
  deriving (Show, Eq)

-- zrodlo: take albo upto
data StreamSource
  = StreamTake Int StreamKind
  | StreamTakeWhile Integer StreamKind
  deriving (Show, Eq)

-- list, count, sum albo max
data Aggregation = AggList | AggCount | AggSum | AggMax
  deriving (Show, Eq)

-- warunek w ONP
data Predicate
  = PIsPrime
  | PIsPalindrome Integer
  | PModEq Integer Integer
  | PBalanced
  | PNonMono
  deriving (Show, Eq)

-- drzewo filtra z ONP
data FilterExpr
  = AlwaysTrue
  | Pred Predicate
  | Not FilterExpr
  | And FilterExpr FilterExpr
  | Or FilterExpr FilterExpr
  deriving (Show, Eq)

-- cale zapytanie
data Query = Query Aggregation StreamSource FilterExpr
  deriving (Show, Eq)

-- wynik zapytania
data QueryResult
  = ResList [Integer]
  | ResCount Integer
  | ResSum Integer
  | ResMax (Maybe Integer)
  deriving (Show, Eq)

-- polecenie REPL
data Command
  = CmdQuery Query
  | CmdAnalyze Integer
  | CmdPythagorean Integer
  | CmdTrace Bool
  | CmdHelp
  | CmdQuit
  deriving (Show, Eq)

-- tekst na liczbe (bez read)
parseInteger :: String -> Either String Integer
parseInteger s = case readMaybe s of
  Just n -> Right n
  Nothing -> Left ("Niepoprawna liczba calkowita: " ++ s)

-- tekst na liczbe >= 0 (do take)
parseNonNegInt :: String -> Either String Int
parseNonNegInt s = do
  n <- parseInteger s
  if n < 0 || n > toInteger (maxBound :: Int)
    then Left ("Wymagana nieujemna liczba typu Int: " ++ s)
    else Right (fromInteger n)

-- nazwa strumienia na typ
parseStreamKind :: String -> Either String StreamKind
parseStreamKind "primes" = Right KPrimes
parseStreamKind "fib" = Right KFib
parseStreamKind "nat" = Right KNat
parseStreamKind s = Left ("Nieznany strumien: " ++ s)

-- czesc take/upto
parseSource :: [String] -> Either String (StreamSource, [String])
parseSource ("take" : kStr : sStr : rest) = do
  k <- parseNonNegInt kStr
  sk <- parseStreamKind sStr
  return (StreamTake k sk, rest)
parseSource ("upto" : limStr : sStr : rest) = do
  lim <- parseInteger limStr
  sk <- parseStreamKind sStr
  return (StreamTakeWhile lim sk, rest)
parseSource _ = Left "Uzycie: <list|count|sum|max> <take k s | upto lim s> [ONP]"

-- parser ONP na stosie
parseRpn :: [String] -> [FilterExpr] -> Either String FilterExpr
parseRpn [] [res] = Right res
parseRpn [] [] = Right AlwaysTrue
parseRpn [] _ = Left "Niepoprawne wyrazenie ONP (zla liczba operatorow lub operandow)."
parseRpn ("NOT" : ts) (a : st) = parseRpn ts (Not a : st)
parseRpn ("AND" : ts) (b : a : st) = parseRpn ts (And a b : st)
parseRpn ("OR" : ts) (b : a : st) = parseRpn ts (Or a b : st)
parseRpn (op : _) _ | op `elem` ["NOT", "AND", "OR"] =
  Left ("Niepoprawne wyrazenie ONP (za malo argumentow dla operatora " ++ op ++ ").")
parseRpn (tok : ts) st = parseAtom tok ts st

-- jeden warunek ONP
parseAtom :: String -> [String] -> [FilterExpr] -> Either String FilterExpr
parseAtom "prime" ts st = parseRpn ts (Pred PIsPrime : st)
parseAtom "balanced" ts st = parseRpn ts (Pred PBalanced : st)
parseAtom "nonmono" ts st = parseRpn ts (Pred PNonMono : st)
parseAtom "palindrome" (bStr : ts) st = do
  b <- parseInteger bStr
  if b < 2
    then Left ("Podstawa palindromu musi wynosic co najmniej 2: " ++ bStr)
    else parseRpn ts (Pred (PIsPalindrome b) : st)
parseAtom "mod" (mStr : rStr : ts) st = do
  m <- parseInteger mStr
  r <- parseInteger rStr
  if m <= 0
    then Left ("Modul musi byc dodatni: " ++ mStr)
    else parseRpn ts (Pred (PModEq m r) : st)
parseAtom tok _ _ = Left ("Nieznany token lub brak argumentow: " ++ tok)

-- tekst na liczbe >= 1
parsePositive :: String -> Either String Integer
parsePositive s = do
  n <- parseInteger s
  if n < 1
    then Left ("Wymagana dodatnia liczba calkowita: " ++ s)
    else Right n

-- slowo na agregacje
parseAggregation :: String -> Either String Aggregation
parseAggregation "list" = Right AggList
parseAggregation "count" = Right AggCount
parseAggregation "sum" = Right AggSum
parseAggregation "max" = Right AggMax
parseAggregation s = Left ("Nieznana komenda: " ++ s)

-- linia REPL na polecenie
parseCommand :: String -> Either String Command
parseCommand line = case words line of
  [] -> Left "Pusta komenda. Wpisz :help, aby zobaczyc komendy."
  [":quit"] -> Right CmdQuit
  [":help"] -> Right CmdHelp
  [":trace", "on"] -> Right (CmdTrace True)
  [":trace", "off"] -> Right (CmdTrace False)
  (":trace" : _) -> Left "Uzycie: :trace on | :trace off"
  ["analyze", nStr] -> CmdAnalyze <$> parsePositive nStr
  ("analyze" : _) -> Left "Uzycie: analyze <n>"
  ["pythagorean", nStr] -> CmdPythagorean <$> parsePositive nStr
  ("pythagorean" : _) -> Left "Uzycie: pythagorean <n>"
  (aggStr : rest) -> do
    agg <- parseAggregation aggStr
    (src, rpnTokens) <- parseSource rest
    flt <- parseRpn rpnTokens []
    return (CmdQuery (Query agg src flt))

-- wypisanie wyniku
instance Reportable QueryResult where
  toReport (ResList xs) = show xs
  toReport (ResCount n) = show n
  toReport (ResSum s) = show s
  toReport (ResMax (Just m)) = show m
  toReport (ResMax Nothing) = "brak (pusty wynik)"

-- warunek jako funkcja
compilePred :: Predicate -> (Integer -> Bool)
compilePred PIsPrime = isPrime
compilePred (PIsPalindrome b) = isPalindromeBase b
compilePred (PModEq m r) = \n -> n `mod` m == r
compilePred PBalanced = balanced
compilePred PNonMono = nonmono

-- filtr jako funkcja Integer -> Bool
compileFilter :: FilterExpr -> (Integer -> Bool)
compileFilter AlwaysTrue = const True
compileFilter (Pred p) = compilePred p
compileFilter (Not e) = not . compileFilter e
compileFilter (And a b) = let fa = compileFilter a; fb = compileFilter b in \x -> fa x && fb x
compileFilter (Or a b) = let fa = compileFilter a; fb = compileFilter b in \x -> fa x || fb x

-- lista liczb strumienia
streamOf :: StreamKind -> [Integer]
streamOf KPrimes = primes
streamOf KFib = fibonacci
streamOf KNat = [1 ..]

-- wybor liczb ze strumienia
selectElems :: StreamSource -> (Integer -> Bool) -> [Integer]
selectElems (StreamTake k sk) p = take k (filter p (streamOf sk))
selectElems (StreamTakeWhile lim sk) p = filter p (takeWhile (<= lim) (streamOf sk))

-- wynik przez foldl' (stala pamiec)
aggregate :: Aggregation -> [Integer] -> QueryResult
aggregate AggList xs = ResList xs
aggregate AggCount xs = ResCount (L.foldl' (\acc _ -> acc + 1) 0 xs)
aggregate AggSum xs = ResSum (L.foldl' (+) 0 xs)
aggregate AggMax xs = case xs of
  [] -> ResMax Nothing
  (y : ys) -> ResMax (Just (L.foldl' max y ys))

-- wykonanie zapytania z dziennikiem
evalQuery :: Query -> Audit QueryResult
evalQuery (Query agg src flt) = do
  tellAudit ("Zrodlo: " ++ show src)
  tellAudit ("Filtr ONP: " ++ show flt)
  let p = compileFilter flt
  return (aggregate agg (selectElems src p))
