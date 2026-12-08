module Main (main) where

import HaskLab.Audit

check :: String -> Bool -> IO Bool
check name ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ name)
  return ok

sample :: Audit Integer
sample = do
  tellAudit "start"
  tellAudit "x = 5"
  return 50

step :: Integer -> Audit Integer
step x = do
  tellAudit ("step " ++ show x)
  return (x + 1)

auditTests :: [IO Bool]
auditTests =
  [ check "runAudit returns value and log" (runAudit sample == (50, ["start", "x = 5"]))
  , check "evalAudit drops the log" (evalAudit sample == 50)
  , check "fmap keeps the log" (fmap (* 2) sample == Audit ["start", "x = 5"] 100)
  , check "monad law: left identity" ((return 7 >>= step) == step 7)
  , check "monad law: right identity" ((sample >>= return) == sample)
  , check "monad law: associativity" (((sample >>= step) >>= step) == (sample >>= (\x -> step x >>= step)))
  ]

main :: IO ()
main = do
  results <- sequence auditTests
  let passed = length (filter id results)
  putStrLn ("Passed " ++ show passed ++ "/" ++ show (length results))