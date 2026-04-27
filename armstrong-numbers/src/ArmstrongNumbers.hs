module ArmstrongNumbers (armstrong) where
import Data.Char (digitToInt)

armstrong :: Int -> Bool
armstrong n =
  n == sum (map ((^ex) . digitToInt) str )
  where
    str = show n
    ex = length str

