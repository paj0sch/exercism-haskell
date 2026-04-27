module LeapYear (isLeapYear) where

isLeapYear :: Integer -> Bool
isLeapYear year =
  case mod year 4 of
    0 -> case mod year 100 of
      0 -> case mod year 400 of
        0 -> True
        _ -> False
      _ -> True
    _ -> False
