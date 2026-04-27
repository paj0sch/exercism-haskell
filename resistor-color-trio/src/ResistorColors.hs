module ResistorColors (Color(..), Resistor(..), label, ohms) where

data Color =
    Black
  | Brown
  | Red
  | Orange
  | Yellow
  | Green
  | Blue
  | Violet
  | Grey
  | White
  deriving (Show, Enum, Bounded, Eq)

newtype Resistor = Resistor { bands :: (Color, Color, Color) }
  deriving Show

label :: Resistor -> String
label r  
  | l > 9 = show (o `div` (10^9)) ++ " gigaohms"
  | l > 6 = show (o `div` (10^6)) ++ " megaohms"
  | l > 3 = show (o `div` (10^3)) ++ " kiloohms"
  | otherwise = show o ++ " ohms"
  where 
    (_,_,z) = bands r
    l = 2 + decode z
    o = ohms r


ohms :: Resistor -> Int
ohms resistor =
  10^ decode z * (10 * decode x + decode y)
  where
    (x,y,z) = bands resistor

decode :: Color -> Int
decode Black = 0
decode Brown = 1
decode Red = 2
decode Orange = 3
decode Yellow = 4
decode Green = 5
decode Blue = 6
decode Violet = 7
decode Grey = 8
decode White = 9
