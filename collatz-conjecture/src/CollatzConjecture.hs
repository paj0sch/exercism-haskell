module CollatzConjecture (collatz) where

collatz :: Integer -> Maybe Integer
collatz n = 
  if n > 0
    then Just $ snd $ rec (n , 0)
    else Nothing

rec :: (Integral a, Num b) => (a, b) -> (a, b)
rec (n, c)
  | n == 1 = (n,c)
  | even n = rec (n `div` 2,c+1)
  | otherwise = rec (3*n+1,c+1)
