-- bez tej opcji GHC trzyma cala liste [1 ..] w pamieci (space leak)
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

-- rodzaj strumienia liczb: KPrimes = primes, KFib = fib, KNat = nat
data StreamKind = KPrimes | KFib | KNat
  deriving (Show, Eq)

-- skad brac liczby: take k (k pasujacych) albo upto lim (do granicy), np. take 5 primes
data StreamSource
  = StreamTake Int StreamKind
  | StreamTakeWhile Integer StreamKind
  deriving (Show, Eq)

-- co zrobic z wybranymi liczbami: list, count, sum albo max
data Aggregation = AggList | AggCount | AggSum | AggMax
  deriving (Show, Eq)

-- pojedynczy warunek w ONP, np. palindrome 10 -> PIsPalindrome 10, mod 4 1 -> PModEq 4 1
data Predicate
  = PIsPrime
  | PIsPalindrome Integer
  | PModEq Integer Integer
  | PBalanced
  | PNonMono
  deriving (Show, Eq)

-- drzewo filtra z ONP, np. prime balanced AND -> And (Pred PIsPrime) (Pred PBalanced)
data FilterExpr
  = AlwaysTrue
  | Pred Predicate
  | Not FilterExpr
  | And FilterExpr FilterExpr
  | Or FilterExpr FilterExpr
  deriving (Show, Eq)

-- cale zapytanie: agregacja, zrodlo i filtr, np. list take 5 primes palindrome 10
data Query = Query Aggregation StreamSource FilterExpr
  deriving (Show, Eq)

-- wynik zapytania: lista, liczba, suma albo maksimum (Nothing, gdy nic nie przeszlo)
data QueryResult
  = ResList [Integer]
  | ResCount Integer
  | ResSum Integer
  | ResMax (Maybe Integer)
  deriving (Show, Eq)

-- polecenie REPL po sparsowaniu linii, np. "analyze 284" -> CmdAnalyze 284
data Command
  = CmdQuery Query
  | CmdAnalyze Integer
  | CmdPythagorean Integer
  | CmdTrace Bool
  | CmdHelp
  | CmdQuit
  deriving (Show, Eq)

-- tekst na liczbe bez read, np. "42" -> Right 42, "x" -> Left z komunikatem
parseInteger :: String -> Either String Integer
parseInteger s = case readMaybe s of
  Just n -> Right n
  Nothing -> Left ("Niepoprawna liczba calkowita: " ++ s)

-- tekst na liczbe >= 0 typu Int (do take), np. "5" -> Right 5, "-1" -> Left
parseNonNegInt :: String -> Either String Int
parseNonNegInt s = do
  n <- parseInteger s
  if n < 0 || n > toInteger (maxBound :: Int)
    then Left ("Wymagana nieujemna liczba typu Int: " ++ s)
    else Right (fromInteger n)

-- nazwa strumienia na typ, np. "fib" -> Right KFib
parseStreamKind :: String -> Either String StreamKind
parseStreamKind "primes" = Right KPrimes
parseStreamKind "fib" = Right KFib
parseStreamKind "nat" = Right KNat
parseStreamKind s = Left ("Nieznany strumien: " ++ s)

-- czesc "take k s" albo "upto lim s" plus reszta tokenow, np. take 5 primes prime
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

-- ONP na stosie: warunki na stos, NOT/AND/OR je zdejmuja, np. prime NOT -> Not (Pred PIsPrime)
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

-- jeden warunek ONP (z argumentami) na stos, np. mod 4 1 -> Pred (PModEq 4 1)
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

-- tekst na liczbe >= 1 (do analyze i pythagorean), np. "0" -> Left
parsePositive :: String -> Either String Integer
parsePositive s = do
  n <- parseInteger s
  if n < 1
    then Left ("Wymagana dodatnia liczba calkowita: " ++ s)
    else Right n

-- pierwsze slowo zapytania na agregacje, np. "count" -> Right AggCount
parseAggregation :: String -> Either String Aggregation
parseAggregation "list" = Right AggList
parseAggregation "count" = Right AggCount
parseAggregation "sum" = Right AggSum
parseAggregation "max" = Right AggMax
parseAggregation s = Left ("Nieznana komenda: " ++ s)

-- cala linia REPL na polecenie albo blad, np. ":trace on" -> Right (CmdTrace True)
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

-- wypisanie wyniku zapytania, np. ResList [5,101] -> "[5,101]", ResCount 687 -> "687"
instance Reportable QueryResult where
  toReport (ResList xs) = show xs
  toReport (ResCount n) = show n
  toReport (ResSum s) = show s
  toReport (ResMax (Just m)) = show m
  toReport (ResMax Nothing) = "brak (pusty wynik)"

-- warunek na funkcje Integer -> Bool, np. PModEq 4 1 -> sprawdza, czy n mod 4 == 1
compilePred :: Predicate -> (Integer -> Bool)
compilePred PIsPrime = isPrime
compilePred (PIsPalindrome b) = isPalindromeBase b
compilePred (PModEq m r) = \n -> n `mod` m == r
compilePred PBalanced = balanced
compilePred PNonMono = nonmono

-- cale drzewo filtra na jedna funkcje Integer -> Bool, np. And a b -> spelnia a i b
compileFilter :: FilterExpr -> (Integer -> Bool)
compileFilter AlwaysTrue = const True
compileFilter (Pred p) = compilePred p
compileFilter (Not e) = not . compileFilter e
compileFilter (And a b) = let fa = compileFilter a; fb = compileFilter b in \x -> fa x && fb x
compileFilter (Or a b) = let fa = compileFilter a; fb = compileFilter b in \x -> fa x || fb x

-- nieskonczona lista liczb dla strumienia, np. KNat -> [1,2,3,...]
streamOf :: StreamKind -> [Integer]
streamOf KPrimes = primes
streamOf KFib = fibonacci
streamOf KNat = [1 ..]

-- wybiera liczby: take bierze k pasujacych, upto tnie do granicy i potem filtruje
selectElems :: StreamSource -> (Integer -> Bool) -> [Integer]
selectElems (StreamTake k sk) p = take k (filter p (streamOf sk))
selectElems (StreamTakeWhile lim sk) p = filter p (takeWhile (<= lim) (streamOf sk))

-- liczy wynik scisle przez foldl' (stala pamiec), np. AggSum [1,2,3] -> ResSum 6
aggregate :: Aggregation -> [Integer] -> QueryResult
aggregate AggList xs = ResList xs
aggregate AggCount xs = ResCount (L.foldl' (\acc _ -> acc + 1) 0 xs)
aggregate AggSum xs = ResSum (L.foldl' (+) 0 xs)
aggregate AggMax xs = case xs of
  [] -> ResMax Nothing
  (y : ys) -> ResMax (Just (L.foldl' max y ys))

-- wykonuje zapytanie i zapisuje w dzienniku zrodlo i filtr, np. list take 5 primes
evalQuery :: Query -> Audit QueryResult
evalQuery (Query agg src flt) = do
  tellAudit ("Zrodlo: " ++ show src)
  tellAudit ("Filtr ONP: " ++ show flt)
  let p = compileFilter flt
  return (aggregate agg (selectElems src p))
