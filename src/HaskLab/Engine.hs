module HaskLab.Engine where

-- największe r, dla którego r*r <= n
isqrt :: Integer -> Integer
isqrt n
  | n < 2 = max 0 n
  | otherwise = go n
  where
    go x
      | y < x = go y
      | otherwise = x
      where
        y = (x + n `div` x) `div` 2