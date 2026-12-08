module HaskLab.Audit
  ( Audit(..)
  , tellAudit
  , runAudit
  , evalAudit
  , Reportable(..)
  ) where

data Audit a = Audit [String] a
  deriving (Show, Eq)

instance Functor Audit where
  fmap f (Audit logs x) = Audit logs (f x)

instance Applicative Audit where
  pure x = Audit [] x
  Audit logsF f <*> Audit logsX x = Audit (logsF ++ logsX) (f x)

instance Monad Audit where
  return = pure
  Audit logsA a >>= k =
    let Audit logsB b = k a
    in Audit (logsA ++ logsB) b

tellAudit :: String -> Audit ()
tellAudit msg = Audit [msg] ()

runAudit :: Audit a -> (a, [String])
runAudit (Audit logs x) = (x, logs)

evalAudit :: Audit a -> a
evalAudit (Audit _ x) = x

class Reportable a where
  toReport :: a -> String
