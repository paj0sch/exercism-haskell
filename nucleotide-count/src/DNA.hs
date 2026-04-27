module DNA (nucleotideCounts, Nucleotide(..)) where

import Prelude hiding (lookup)
import Data.Map (Map, insert, lookup, adjust, empty)
import Data.List (find)

data Nucleotide = A | C | G | T deriving (Eq, Ord, Show)

nucleotideCounts :: String -> Either String (Map Nucleotide Int)
nucleotideCounts xs = 
  case valid xs of
    Nothing -> Right $ helper (map conversion xs) empty 
    Just y -> Left $ "Bad character" ++ [y] ++ "in sequence"

helper :: [Nucleotide] -> Map Nucleotide Int -> Map Nucleotide Int
helper [] m = m
helper (x:xs) m = 
  case lookup x m of
    Nothing -> helper xs (insert x 1 m)
    Just _ -> helper xs (adjust (1+) x m)

conversion :: Char -> Nucleotide
conversion x 
  | x == 'A' = A
  | x == 'C' = C
  | x == 'G' = G
  | x == 'T' = T
  

valid :: [Char] -> Maybe Char
valid = find (`notElem` "GCTA")
