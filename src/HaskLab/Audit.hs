module HaskLab.Audit
  ( Audit(..)
  , tellAudit
  , runAudit
  , evalAudit
  , Reportable(..)
  ) where

-- dziennik i wynik
data Audit a = Audit [String] a
  deriving (Show, Eq)

-- fmap zmienia tylko wynik
instance Functor Audit where
  fmap f (Audit logs x) = Audit logs (f x)

-- pure bez wpisow, <*> skleja dzienniki
instance Applicative Audit where
  pure x = Audit [] x
  Audit logsF f <*> Audit logsX x = Audit (logsF ++ logsX) (f x)

-- >>= skleja dzienniki kolejnych krokow
instance Monad Audit where
  return = pure
  Audit logsA a >>= k =
    let Audit logsB b = k a
    in Audit (logsA ++ logsB) b

-- dopisuje wpis do dziennika
tellAudit :: String -> Audit ()
tellAudit msg = Audit [msg] ()

-- wynik i dziennik
runAudit :: Audit a -> (a, [String])
runAudit (Audit logs x) = (x, logs)

-- sam wynik
evalAudit :: Audit a -> a
evalAudit (Audit _ x) = x

-- typ, ktory umie sie wypisac
class Reportable a where
  toReport :: a -> String
