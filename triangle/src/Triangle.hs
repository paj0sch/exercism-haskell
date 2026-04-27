module Triangle (TriangleType(..), triangleType) where

data TriangleType = Equilateral
                  | Isosceles
                  | Scalene
                  | Illegal
                  deriving (Eq, Show)

triangleType :: (Num a, Ord a) => a -> a -> a -> TriangleType
triangleType a b c =
  if legal a b c 
    then classify a b c
    else Illegal

legal :: (Ord a, Num a) => a -> a -> a -> Bool
legal a b c 
  | a == 0 || b == 0 || c == 0 = False
  | a + b >= c
  , b + c >= a
  , a + c >= b = True
  | otherwise = False

classify :: Eq a => a -> a -> a -> TriangleType
classify a b c
  | a == b && b == c = Equilateral
  | a == b || b == c || a == c = Isosceles
  | otherwise = Scalene
