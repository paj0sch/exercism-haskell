module DND ( Character(..)
           , ability
           , modifier
           , character
           ) where

import Test.QuickCheck
import Data.List (sort)

data Character = Character
  { strength     :: Int
  , dexterity    :: Int
  , constitution :: Int
  , intelligence :: Int
  , wisdom       :: Int
  , charisma     :: Int
  , hitpoints    :: Int
  }
  deriving (Show, Eq)

modifier :: Int -> Int
modifier x = (x-10) `div` 2

ability :: Gen Int
-- ability = choose (3,18)
ability = do
  rolls <- sequence $ [ d6 | _ <- [1..4]]
  return $ sum $ tail $ sort rolls

d6 :: Gen Int
d6 = choose (1,6)

character :: Gen Character
character = arbitrary

instance Arbitrary Character where
  arbitrary = do
    str <- ability
    dex <- ability
    con <- ability
    int <- ability
    wis <- ability
    cha <- ability
    return $ Character str dex con int wis cha $ 10 + modifier con

