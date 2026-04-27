module DNA (toRNA) where
import Data.List (find)

toRNA :: String -> Either Char String
toRNA xs =
  case find (`notElem` "GCTA") xs of
    Nothing -> Right $ map trans xs
    Just a -> Left a

trans :: Char -> Char
trans x 
  | x == 'G' = 'C'
  | x == 'C' = 'G'
  | x == 'T' = 'A'
  | x == 'A' = 'U'
  | otherwise = ' '

