module Main (main) where

import Control.Monad (unless)
import Data.Either (isLeft)
import System.Exit (exitFailure)

import HaskLab.Audit
import HaskLab.Engine
import HaskLab.Query

-- wypisuje PASS/FAIL i zwraca wynik testu
check :: String -> Bool -> IO Bool
check name ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ name)
  return ok

-- porownuje wynik z oczekiwanym; przy bledzie pokazuje obie wartosci
checkEq :: (Eq a, Show a) => String -> a -> a -> IO Bool
checkEq name actual expected
  | actual == expected = check name True
  | otherwise = do
      _ <- check name False
      putStrLn ("     oczekiwano: " ++ show expected)
      putStrLn ("     otrzymano:  " ++ show actual)
      return False

-- linia zapytania -> wynik evalQuery (Nothing, gdy to nie jest poprawne zapytanie)
queryResult :: String -> Maybe QueryResult
queryResult line = case parseCommand line of
  Right (CmdQuery q) -> Just (evalAudit (evalQuery q))
  _ -> Nothing

-- linia zapytania -> dziennik Audit z evalQuery
queryLog :: String -> [String]
queryLog line = case parseCommand line of
  Right (CmdQuery q) -> snd (runAudit (evalQuery q))
  _ -> []

-- test: zapytanie z REPL daje oczekiwany wynik
queryIs :: String -> QueryResult -> IO Bool
queryIs line expected = checkEq line (queryResult line) (Just expected)

-- test: bledna linia musi dac Left (komunikat [BLAD] w REPL)
rejects :: String -> IO Bool
rejects line = check ("rejects: \"" ++ line ++ "\"") (isLeft (parseCommand line))

-- czy pythagorean n zwraca pierwotna trojke o obwodzie <= n (albo brak dla n < 12)
pythagoreanOk :: Integer -> Bool
pythagoreanOk n = case prTriple (evalAudit (pythagorean n)) of
  Nothing -> n < 12
  Just (a, b, c) -> a * a + b * b == c * c && gcd a (gcd b c) == 1 && a + b + c <= n

-- przykladowe obliczenie do testow monady: wynik 50, dziennik ["start", "x = 5"]
sample :: Audit Integer
sample = do
  tellAudit "start"
  tellAudit "x = 5"
  return 50

-- jeden krok z wpisem do dziennika, np. step 7 -> wynik 8, dziennik ["step 7"]
step :: Integer -> Audit Integer
step x = do
  tellAudit ("step " ++ show x)
  return (x + 1)

-- testy monady Audit i jej praw (tozsamosc lewa i prawa, lacznosc)
auditTests :: [IO Bool]
auditTests =
  [ checkEq "tellAudit adds one log entry" (runAudit (tellAudit "a")) ((), ["a"])
  , checkEq "pure has an empty log" (runAudit (pure 3 :: Audit Integer)) (3, [])
  , checkEq "runAudit returns value and log" (runAudit sample) (50, ["start", "x = 5"])
  , checkEq "evalAudit drops the log" (evalAudit sample) 50
  , checkEq "fmap keeps the log" (fmap (* 2) sample) (Audit ["start", "x = 5"] 100)
  , checkEq "<*> joins both logs in order" (Audit ["f"] (+ 1) <*> Audit ["x"] 1) (Audit ["f", "x"] (2 :: Integer))
  , checkEq "functor law: fmap id" (fmap id sample) sample
  , checkEq "monad law: left identity" (return 7 >>= step) (step 7)
  , checkEq "monad law: right identity" (sample >>= return) sample
  , checkEq "monad law: associativity" ((sample >>= step) >>= step) (sample >>= (\x -> step x >>= step))
  ]

-- testy rdzenia: dzielniki, klasyfikacja, liczby pierwsze, cyfry, Fibonacci, analyze
engineTests :: [IO Bool]
engineTests =
  [ checkEq "divisors 28" (divisors 28) [1, 2, 4, 7, 14, 28]
  , checkEq "properDivisors 12" (properDivisors 12) [1, 2, 3, 4, 6]
  , checkEq "aliquotSum 284 and 220 (amicable pair)" (aliquotSum 284, aliquotSum 220) (220, 284)
  , checkEq "classifyNumber 284 / 28 / 12" (map classifyNumber [284, 28, 12]) [Deficient, Perfect, Abundant]
  , checkEq "first 10 primes" (take 10 primes) [2, 3, 5, 7, 11, 13, 17, 19, 23, 29]
  , checkEq "100th prime (lazy stream)" (take 1 (drop 99 primes)) [541]
  , checkEq "isPrime on small cases" (map isPrime [0, 1, 2, 9, 91, 97]) [False, False, True, False, False, True]
  , check "isPrime agrees with primes up to 1000" (filter isPrime [1 .. 1000] == takeWhile (<= 1000) primes)
  , checkEq "primeFactors 284" (primeFactors 284) [(2, 2), (71, 1)]
  , checkEq "primeFactors 360" (primeFactors 360) [(2, 3), (3, 2), (5, 1)]
  , checkEq "primeFactors 1" (primeFactors 1) []
  , checkEq "toDigitsBase 2 6" (toDigitsBase 2 6) [1, 1, 0]
  , checkEq "toDigitsBase 10 1203" (toDigitsBase 10 1203) [1, 2, 0, 3]
  , check "585 is a palindrome in base 10 and 2" (isPalindromeBase 10 585 && isPalindromeBase 2 585)
  , check "284 is not a palindrome in base 10" (not (isPalindromeBase 10 284))
  , checkEq "first 10 Fibonacci numbers" (take 10 fibonacci) [1, 1, 2, 3, 5, 8, 13, 21, 34, 55]
  , checkEq "analyze 284 (report)" (toReport (evalAudit (analyzeNumber 284)))
      "284 | Klasa: Deficient | Czynniki: [(2,2),(71,1)] | Palindrom(10/2): Nie/Nie"
  , checkEq "analyze 585 (report)" (toReport (evalAudit (analyzeNumber 585)))
      "585 | Klasa: Deficient | Czynniki: [(3,2),(5,1),(13,1)] | Palindrom(10/2): Tak/Tak"
  , check "analyzeNumber writes at least 2 log entries" (length (snd (runAudit (analyzeNumber 284))) >= 2)
  ]

-- testy wariantu D: balanced, nonmono i pythagorean
variantTests :: [IO Bool]
variantTests =
  [ check "balanced 3737 and 1231222 (examples from the task)" (balanced 3737 && balanced 1231222)
  , check "balanced 1234 is False" (not (balanced 1234))
  , check "nonmono 253 (example from the task)" (nonmono 253)
  , checkEq "nonmono on monotonic numbers" (map nonmono [123, 321, 1223, 5555]) [False, False, False, False]
  , checkEq "pythagorean 12" (prTriple (evalAudit (pythagorean 12))) (Just (3, 4, 5))
  , checkEq "pythagorean 30" (prTriple (evalAudit (pythagorean 30))) (Just (5, 12, 13))
  , checkEq "pythagorean 100 falls back to perimeter 90" (prTriple (evalAudit (pythagorean 100))) (Just (9, 40, 41))
  , checkEq "pythagorean 11 has no triple" (prTriple (evalAudit (pythagorean 11))) Nothing
  , checkEq "pythagorean 12 (report)" (toReport (evalAudit (pythagorean 12))) "(3,4,5)"
  , check "pythagorean writes to the audit log" (not (null (snd (runAudit (pythagorean 12)))))
  , check "pythagorean 1..300 gives only valid primitive triples" (all pythagoreanOk [1 .. 300])
  ]

-- poprawne linie i oczekiwany wynik parsowania
validParserTests :: [IO Bool]
validParserTests =
  [ checkEq "RPN example from the task"
      (parseCommand "list take 5 primes palindrome 10 mod 4 1 AND")
      (Right (CmdQuery (Query AggList (StreamTake 5 KPrimes) (And (Pred (PIsPalindrome 10)) (Pred (PModEq 4 1))))))
  , checkEq "upto query"
      (parseCommand "sum upto 100 fib mod 2 0")
      (Right (CmdQuery (Query AggSum (StreamTakeWhile 100 KFib) (Pred (PModEq 2 0)))))
  , checkEq "no RPN tokens means AlwaysTrue"
      (parseCommand "count take 3 nat")
      (Right (CmdQuery (Query AggCount (StreamTake 3 KNat) AlwaysTrue)))
  , checkEq "NOT and OR"
      (parseRpn (words "prime balanced NOT OR") [])
      (Right (Or (Pred PIsPrime) (Not (Pred PBalanced))))
  , checkEq "variant D predicates"
      (parseRpn (words "balanced nonmono AND") [])
      (Right (And (Pred PBalanced) (Pred PNonMono)))
  , checkEq "analyze command" (parseCommand "analyze 284") (Right (CmdAnalyze 284))
  , checkEq "pythagorean command" (parseCommand "pythagorean 12") (Right (CmdPythagorean 12))
  , checkEq ":trace on" (parseCommand ":trace on") (Right (CmdTrace True))
  , checkEq ":quit" (parseCommand ":quit") (Right CmdQuit)
  ]

-- bledne linie, ktore parser musi odrzucic
invalidLines :: [String]
invalidLines =
  [ "list take 5 primes palindrome 10 AND" -- za malo argumentow dla AND (przyklad z tresci)
  , "list take 5 primes prime prime" -- za duzo operandow
  , "list take 5 primes mod 4" -- brak argumentu predykatu
  , "list take 5 primes foo" -- nieznany token
  , "list take -1 primes" -- ujemne k
  , "list take x primes" -- to nie jest liczba
  , "list take 5 squares" -- nieznany strumien
  , "avg take 5 primes" -- nieznana agregacja
  , "analyze -5" -- analyze tylko dla liczb dodatnich
  , "analyze" -- brak argumentu
  , "" -- pusta linia
  ]

-- wszystkie testy parsera: poprawne linie i odrzucanie blednych
parserTests :: [IO Bool]
parserTests = validParserTests ++ map rejects invalidLines

-- testy wykonania zapytan (evalQuery) na przykladach z tresci
queryTests :: [IO Bool]
queryTests =
  [ queryIs "list take 5 primes palindrome 10 mod 4 1 AND" (ResList [5, 101, 181, 313, 353])
  , queryIs "sum upto 100 fib mod 2 0" (ResSum 44)
  , queryIs "count upto 100 nat prime" (ResCount 25)
  , queryIs "max upto 50 primes" (ResMax (Just 47))
  , queryIs "max upto 1 primes" (ResMax Nothing)
  , queryIs "list take 5 primes balanced nonmono AND" (ResList [101, 131, 151, 181, 191])
  , check "compileFilter: NOT prime accepts 4" (compileFilter (Not (Pred PIsPrime)) 4)
  , check "evalQuery writes to the audit log" (not (null (queryLog "count take 3 nat")))
  ]

-- grupy testow z naglowkami wypisywanymi przed kazda grupa
sections :: [(String, [IO Bool])]
sections =
  [ ("Audit (monada i prawa monady)", auditTests)
  , ("Engine (teoria liczb i strumienie)", engineTests)
  , ("Wariant D", variantTests)
  , ("Parser ONP i komend", parserTests)
  , ("Zapytania (evalQuery)", queryTests)
  ]

-- wypisuje naglowek grupy i uruchamia jej testy
runSection :: (String, [IO Bool]) -> IO [Bool]
runSection (title, tests) = do
  putStrLn ("== " ++ title)
  sequence tests

-- uruchamia wszystkie grupy, wypisuje Passed x/y i konczy bledem, gdy cos nie przeszlo
main :: IO ()
main = do
  results <- concat <$> mapM runSection sections
  let passed = length (filter id results)
      total = length results
  putStrLn ("Passed " ++ show passed ++ "/" ++ show total)
  unless (passed == total) exitFailure
