module Acronym (abbreviate) where
import Data.Char (toUpper, isUpper)

abbreviate :: String -> String
abbreviate xs = concatMap abbWord (words $ map strip xs)

strip :: Char -> Char
strip c =
  case c of
    '-' -> ' '
    '_' -> ' '
    _ -> c

abbWord :: [Char] -> [Char]
abbWord [] = []
abbWord w@(x:xs) =
  if all isUpper w 
    then [x] 
    else toUpper x : filter isUpper xs
