module IsbnVerifier (isbn) where

-- import Data.List.Utils
import Data.Char (isNumber, digitToInt)

isbn :: String -> Bool
isbn str
 | valid && check == 'X' = (res (trans pref) + 10) `mod` 11 == 0
 | valid = res (trans cstr) `mod` 11 == 0
 | otherwise = False
  where cstr = replace '-' "" str
        pref = init cstr
        check = last cstr
        valid = length cstr == 10 && all isNumber pref && numOrX check
        res xs = sum $ zipWith (*) (reverse [1..10]) xs
        trans = map digitToInt



numOrX :: Char -> Bool
numOrX c = isNumber c || c == 'X'

replace :: Char -> String -> String -> String
replace _ _ [] = []
replace a b (x:xs) =
  if a == x
    then b ++ replace a b xs
    else x : replace a b xs

