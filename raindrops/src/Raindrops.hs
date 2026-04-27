module Raindrops (convert) where

convert :: Int -> String
convert n =
  if null res
    then show n
    else res
  where res = pling n ++ plang n ++ plong n
        pling n = if n `mod` 3 == 0 then "Pling" else []
        plang n = if n `mod` 5 == 0 then "Plang" else []
        plong n = if n `mod` 7 == 0 then "Plong" else []
