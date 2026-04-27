module PerfectNumbers (classify, Classification(..)) where

data Classification = Deficient | Perfect | Abundant deriving (Eq, Show)

classify :: Int -> Maybe Classification
classify n 
  | n <= 0 = Nothing
  | a == n = Just Perfect
  | a > n = Just Abundant
  | a < n = Just Deficient
  where 
    a = aliquotSum n

aliquotSum :: Int -> Int
aliquotSum n = sum $ [x | x <- [1..n-1], n `mod` x == 0] 

