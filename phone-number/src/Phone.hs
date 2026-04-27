module Phone (number) where
import Data.Char (isNumber)

number :: String -> Maybe String
number xs =
  case length num of
    10 -> valid num
    11 -> if head num == '1'
      then valid $ tail num
      else Nothing
    _ -> Nothing
  where
    num = clean xs

clean :: String -> String
clean = filter isNumber

valid :: String -> Maybe String
valid s =
  if (head s `elem` illegal) || (s!!3 `elem` illegal) 
    then Nothing 
    else Just s
  where
    illegal = "10"
