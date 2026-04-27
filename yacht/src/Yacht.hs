module Yacht (yacht, Category(..)) where
import Data.List (sort, group)

data Category = Ones
              | Twos
              | Threes
              | Fours
              | Fives
              | Sixes
              | FullHouse
              | FourOfAKind
              | LittleStraight
              | BigStraight
              | Choice
              | Yacht

yacht :: Category -> [Int] -> Int
yacht Ones dice = sum $ filter (== 1) dice
yacht Twos dice = go 2 dice
yacht Threes dice = go 3 dice
yacht Fours dice = go 4 dice
yacht Fives dice = go 5 dice
yacht Sixes dice = go 6 dice
yacht FullHouse dice = 
  if length grp == 2
    then sum $ map (\xs -> if length xs == 3 || length xs == 2 then sum xs else 0) grp
    else 0
  where
    grp = group $ sort dice
  -- sum $ map (\xs -> if length xs == 3 || length xs == 2 then sum xs else 0) $ group $ sort dice
yacht FourOfAKind dice = sum $ map (\xs -> if length xs >= 4 then sum (take 4 xs) else 0) $ group $ sort dice
yacht LittleStraight dice = if sort dice == [1,2,3,4,5] then 30 else 0
yacht BigStraight dice = if sort dice == [2,3,4,5,6] then 30 else 0
yacht Choice dice = sum dice
yacht Yacht dice = if length (group dice) == 1 then 50 else 0

go :: Int -> [Int] -> Int
go n d = sum $ filter (== n) d
