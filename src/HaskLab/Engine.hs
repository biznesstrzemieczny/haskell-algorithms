module HaskLab.Engine
  ( divisors,
    properDivisors,
    aliquotSum,
    NumberClass (..),
    classifyNumber,
    primes,
    isPrime,
    primeFactors,
    toDigitsBase,
    isPalindromeBase,
    fibonacci,
    NumberProfile (..),
    analyzeNumber,
    balanced,
    nonmono,
    PythagoreanResult (..),
    pythagorean,
  )
where

import Data.Maybe (listToMaybe)
import HaskLab.Audit

-- wszystkie dzielniki n rosnaco, np. 28 -> [1,2,4,7,14,28]
divisors :: Integer -> [Integer]
divisors n
  | n <= 0 = []
  | otherwise = small ++ reverse large
  where
    small = [d | d <- takeWhile (\x -> x * x <= n) [1 ..], n `mod` d == 0]
    large = [n `div` d | d <- small, d * d /= n]

-- dzielniki n mniejsze od n, np. 12 -> [1,2,3,4,6]
properDivisors :: Integer -> [Integer]
properDivisors n = filter (< n) (divisors n)

-- suma dzielnikow wlasciwych s(n), np. 284 -> 220
aliquotSum :: Integer -> Integer
aliquotSum n = sum (properDivisors n)

-- rodzaj liczby: Deficient gdy s(n) < n, Perfect gdy s(n) = n, Abundant gdy s(n) > n
data NumberClass = Deficient | Perfect | Abundant
  deriving (Show, Eq)

-- rodzaj liczby n, np. 284 -> Deficient, 28 -> Perfect, 12 -> Abundant
classifyNumber :: Integer -> NumberClass
classifyNumber n = case compare (aliquotSum n) n of
  LT -> Deficient
  EQ -> Perfect
  GT -> Abundant

-- nieskonczona lista liczb pierwszych, np. take 5 primes -> [2,3,5,7,11]
primes :: [Integer]
primes = 2 : 3 : filter isPrimeByStream [5, 7 ..]
  where
    isPrimeByStream n =
      all (\p -> n `mod` p /= 0) (takeWhile (\p -> p * p <= n) primes)

-- czy n jest liczba pierwsza, np. 97 -> True, 100 -> False
isPrime :: Integer -> Bool
isPrime n
  | n < 2 = False
  | n == 2 || n == 3 = True
  | even n || n `mod` 3 == 0 = False
  | otherwise = go 5
  where
    go d
      | d * d > n = True
      | n `mod` d == 0 || n `mod` (d + 2) == 0 = False
      | otherwise = go (d + 6)

-- rozklad n na czynniki pierwsze (czynnik, wykladnik), np. 284 -> [(2,2),(71,1)]
primeFactors :: Integer -> [(Integer, Integer)]
primeFactors n
  | n < 2 = []
  | otherwise = go n primes
  where
    go 1 _ = []
    go m (p : restPs)
      | p * p > m = [(m, 1)]
      | m `mod` p == 0 =
          let (e, m') = stripFactor m p 0
           in (p, e) : go m' restPs
      | otherwise = go m restPs
    go _ [] = []

    stripFactor m p acc
      | m `mod` p == 0 = stripFactor (m `div` p) p (acc + 1)
      | otherwise = (acc, m)

-- cyfry n w systemie o podstawie b, np. toDigitsBase 2 6 -> [1,1,0]
toDigitsBase :: Integer -> Integer -> [Integer]
toDigitsBase b n
  | b < 2 = error "Podstawa systemu musi wynosic co najmniej 2"
  | n == 0 = [0]
  | otherwise = reverse (go n)
  where
    go 0 = []
    go m = let (q, r) = m `divMod` b in r : go q

-- czy n jest palindromem w podstawie b, np. isPalindromeBase 2 585 -> True
isPalindromeBase :: Integer -> Integer -> Bool
isPalindromeBase b n = let ds = toDigitsBase b n in ds == reverse ds

-- czy lista jest niemalejaca albo nierosnaca, np. [1,2,2,5] -> True, [2,5,3] -> False
isMonotonic :: (Ord a) => [a] -> Bool
isMonotonic xs = nonDecreasing xs || nonIncreasing xs
  where
    nonDecreasing ys = and (zipWith (<=) ys (drop 1 ys))
    nonIncreasing ys = and (zipWith (>=) ys (drop 1 ys))

-- nieskonczony ciag Fibonacciego, np. take 7 fibonacci -> [1,1,2,3,5,8,13]
fibonacci :: [Integer]
fibonacci = 1 : 1 : zipWith (+) fibonacci (drop 1 fibonacci)

-- profil liczby dla analyze, np. 284: Deficient, [(2,2),(71,1)], palindrom Nie/Nie
data NumberProfile = NumberProfile
  { npValue :: Integer,
    npClass :: NumberClass,
    npFactors :: [(Integer, Integer)],
    npPal10 :: Bool,
    npPal2 :: Bool
  }
  deriving (Show, Eq)

-- wypisanie profilu: 284 | Klasa: Deficient | Czynniki: [(2,2),(71,1)] | Palindrom(10/2): Nie/Nie
instance Reportable NumberProfile where
  toReport p =
    show (npValue p)
      ++ " | Klasa: "
      ++ show (npClass p)
      ++ " | Czynniki: "
      ++ show (npFactors p)
      ++ " | Palindrom(10/2): "
      ++ yesNo (npPal10 p)
      ++ "/"
      ++ yesNo (npPal2 p)

-- True/False jako Tak/Nie
yesNo :: Bool -> String
yesNo True = "Tak"
yesNo False = "Nie"

-- komenda analyze: liczy profil i zapisuje kroki w dzienniku, np. analyze 284
analyzeNumber :: Integer -> Audit NumberProfile
analyzeNumber n = do
  let numClass = classifyNumber n
  tellAudit
    ( "Klasyfikacja dzielnikowa: "
        ++ show numClass
        ++ " (s("
        ++ show n
        ++ ") = "
        ++ show (aliquotSum n)
        ++ ")"
    )
  let factors = primeFactors n
  tellAudit ("Faktoryzacja: " ++ show factors)
  return (NumberProfile n numClass factors (isPalindromeBase 10 n) (isPalindromeBase 2 n))

-- czy suma pierwszej polowy cyfr = suma drugiej (srodkowa w obu), np. 3737, 1231222 -> True
balanced :: Integer -> Bool
balanced n = sum left == sum right
  where
    digits = toDigitsBase 10 n
    half = (length digits + 1) `div` 2
    left = take half digits
    right = drop (length digits - half) digits

-- czy cyfry nie sa monotoniczne, np. 253 -> True, 123 -> False
nonmono :: Integer -> Bool
nonmono n = not (isMonotonic (toDigitsBase 10 n))

-- najwieksze r, dla ktorego r*r <= n, np. 15 -> 3
isqrt :: Integer -> Integer
isqrt n
  | n < 0 = error "isqrt: argument ujemny"
  | n < 2 = n
  | otherwise = go n
  where
    go x =
      let next = (x + n `div` x) `div` 2
       in if next >= x then x else go next

-- wynik komendy pythagorean: limit obwodu i znaleziona trojka, np. 12 i Just (3,4,5)
data PythagoreanResult = PythagoreanResult
  { prLimit :: Integer,
    prTriple :: Maybe (Integer, Integer, Integer)
  }
  deriving (Show, Eq)

-- wypisanie wyniku: (3,4,5) albo brak pierwotnej trojki o obwodzie <= 11
instance Reportable PythagoreanResult where
  toReport r = case prTriple r of
    Nothing -> "brak pierwotnej trojki o obwodzie <= " ++ show (prLimit r)
    Just t -> show t

-- pierwotne trojki o obwodzie p ze wzoru Euklidesa, np. 30 -> [(5,12,13)]
triplesWithPerimeter :: Integer -> [(Integer, Integer, Integer)]
triplesWithPerimeter p =
  [ (min a b, max a b, c)
  | m <- [2 .. isqrt (p `div` 2)],
    k <- [1 .. m - 1],
    odd (m - k),
    gcd m k == 1,
    let a = m * m - k * k,
    let b = 2 * m * k,
    let c = m * m + k * k,
    a + b + c == p
  ]

-- komenda pythagorean: trojka o obwodzie n albo najwiekszym mniejszym, np. 100 -> (9,40,41)
pythagorean :: Integer -> Audit PythagoreanResult
pythagorean n = do
  tellAudit ("Szukam pierwotnej trojki o obwodzie <= " ++ show n)
  let best = listToMaybe [t | p <- [n, n - 1 .. 12], t <- triplesWithPerimeter p]
  tellAudit ("Wybrano: " ++ maybe "brak" show best)
  return (PythagoreanResult n best)