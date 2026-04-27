module Grains (square, total) where

square :: Integer -> Maybe Integer
square n =
  if n > 0 && n < 65 
    then Just $ 2 ^ (n-1) 
    else Nothing

total :: Integer
total = sum $ map (2^) [0..63]
 
