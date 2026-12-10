module HaskLab.Audit
  ( Audit(..)
  , tellAudit
  , runAudit
  , evalAudit
  , Reportable(..)
  ) where

-- pierwsze pole to dziennik (lista wpisow), drugie to wynik
data Audit a = Audit [String] a
  deriving (Show, Eq)

-- fmap zmienia tylko wynik, dziennika nie rusza
instance Functor Audit where
  fmap f (Audit logs x) = Audit logs (f x)

-- pure: wynik bez wpisow; <*>: wynik funkcji na argumencie, dzienniki sklejone (najpierw lewy)
instance Applicative Audit where
  pure x = Audit [] x
  Audit logsF f <*> Audit logsX x = Audit (logsF ++ logsX) (f x)

-- >>=: bierzemy wynik pierwszego kroku, przekazujemy go do k i doklejamy dziennik k na koniec.
-- Kazda linijka bloku do to wlasnie takie >>=, dlatego notatki sklejaja sie same.
instance Monad Audit where
  return = pure
  Audit logsA a >>= k =
    let Audit logsB b = k a
    in Audit (logsA ++ logsB) b

-- dopisuje jeden wpis do dziennika (wynik: pusta krotka)
tellAudit :: String -> Audit ()
tellAudit msg = Audit [msg] ()

-- zwraca wynik razem z dziennikiem
runAudit :: Audit a -> (a, [String])
runAudit (Audit logs x) = (x, logs)

-- zwraca sam wynik, dziennik pomija
evalAudit :: Audit a -> a
evalAudit (Audit _ x) = x

-- kazdy typ wyniku umie zamienic sie na tekst do wypisania w REPL;
-- instancje sa w Engine.hs (NumberProfile, PythagoreanResult) i Query.hs (QueryResult)
class Reportable a where
  toReport :: a -> String
