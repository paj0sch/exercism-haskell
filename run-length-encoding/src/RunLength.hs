module RunLength (decode, encode) where
import Data.List (group)
import Data.Char (isNumber)

decode :: String -> String
decode [] = []
decode s@(x:xs) = 
  if isNumber x
    then replicate count (head next) ++ decode (tail next)
    else x : decode xs
    where
      count = read $ takeWhile isNumber s
      next = dropWhile isNumber s

encode :: String -> String
encode text =
  concatMap go (group text)

go :: String -> String
go [] = []
go xs 
  | len > 1 = show (length xs) ++ [head xs]
  | len == 1 = xs
  | otherwise = ""
  where len = length xs
