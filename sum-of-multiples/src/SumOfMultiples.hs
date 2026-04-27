module SumOfMultiples (sumOfMultiples) where
import Data.List (nub)

sumOfMultiples :: [Integer] -> Integer -> Integer
sumOfMultiples factors limit =
   sum $ nub $ concat $ mapValues factors limit

mapValues :: [Integer] -> Integer -> [[Integer]]
mapValues items limit = map (genValues limit) items

genValues :: Integer -> Integer -> [Integer]
genValues limit val = 
  case val of
    0 -> [0]
    _ -> takeWhile ( < limit) [val,2*val..]
