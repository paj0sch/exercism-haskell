module Hamming (distance) where

distance :: String -> String -> Maybe Int
distance xs ys = 
  if length xs == length ys 
    then Just $ calc xs ys
    else Nothing

calc :: String -> String -> Int
calc [] _ = 0
calc _ [] = 0
calc (x:xs) (y:ys) =
  if x == y
    then 0 + calc xs ys
    else 1 + calc xs ys
