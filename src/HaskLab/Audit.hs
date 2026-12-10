module HaskLab.Audit
  ( Audit(..)
  , tellAudit
  , runAudit
  , evalAudit
  , Reportable(..)
  ) where

-- obliczenie z dziennikiem: najpierw lista wpisow, potem wynik, np. Audit ["start"] 5
data Audit a = Audit [String] a
  deriving (Show, Eq)

-- fmap zmienia tylko wynik, dziennik zostaje, np. fmap (+1) (Audit ["a"] 1) -> Audit ["a"] 2
instance Functor Audit where
  fmap f (Audit logs x) = Audit logs (f x)

-- pure: wynik bez wpisow; <*>: wynik funkcji na argumencie, dzienniki sklejone (najpierw lewy)
instance Applicative Audit where
  pure x = Audit [] x
  Audit logsF f <*> Audit logsX x = Audit (logsF ++ logsX) (f x)

-- >>= przekazuje wynik do k i dokleja jego dziennik; tak dziala kazda linijka bloku do
instance Monad Audit where
  return = pure
  Audit logsA a >>= k =
    let Audit logsB b = k a
    in Audit (logsA ++ logsB) b

-- dopisuje jeden wpis do dziennika, np. tellAudit "start" -> Audit ["start"] ()
tellAudit :: String -> Audit ()
tellAudit msg = Audit [msg] ()

-- wynik razem z dziennikiem, np. runAudit (Audit ["a"] 5) -> (5, ["a"])
runAudit :: Audit a -> (a, [String])
runAudit (Audit logs x) = (x, logs)

-- sam wynik bez dziennika, np. evalAudit (Audit ["a"] 5) -> 5
evalAudit :: Audit a -> a
evalAudit (Audit _ x) = x

-- typ, ktory umie sie wypisac w REPL; instancje sa w Engine.hs i Query.hs
class Reportable a where
  toReport :: a -> String
