module Robot
    ( Bearing(East,North,South,West)
    , bearing
    , coordinates
    , mkRobot
    , move
    ) where

data Bearing = North
             | East
             | South
             | West
             deriving (Eq, Show)

type Robot = (Bearing, Coords)
type Coords = (Integer, Integer)

bearing :: Robot -> Bearing
bearing = fst

coordinates :: Robot -> (Integer, Integer)
coordinates = snd

mkRobot :: Bearing -> (Integer, Integer) -> Robot
mkRobot d c = (d,c)

move :: Robot -> String -> Robot
move r [] = r
move r (i:is) = 
  if i == 'A'
    then move (advance r) is
    else move (turn r i) is

turn :: Robot -> Char -> Robot
turn (b,cs) d = 
  if d == 'L'
    then (nb 3, cs)
    else (nb 1, cs)
  where
    hrs = [North, East, South, West]
    l1 = cycle hrs
    l2 = dropWhile (/= b) l1
    nb n = l2!!n

advance :: Robot -> Robot
advance (b,(x,y)) = 
  case b of
    North -> (b,(x,y+1))
    East -> (b,(x+1,y))
    South -> (b,(x,y-1))
    West -> (b,(x-1,y))
