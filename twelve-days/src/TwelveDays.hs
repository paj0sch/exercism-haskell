module TwelveDays (recite) where
import Data.List (intercalate)

recite :: Int -> Int -> [String]
recite start stop = 
  map day [start..stop]

day :: Int -> String
day n = 
  "On the " ++ toString n ++ " day of Christmas my true love gave to me: " ++ gifts n


gifts 1 = "a Partridge in a Pear Tree."
gifts x = 
  intercalate ", " $ reverse $ take x allGifts
  where
    allGifts = [  "and a Partridge in a Pear Tree."
                , "two Turtle Doves" 
                , "three French Hens"
                , "four Calling Birds"
                , "five Gold Rings"
                , "six Geese-a-Laying"
                , "seven Swans-a-Swimming"
                , "eight Maids-a-Milking"
                , "nine Ladies Dancing"
                , "ten Lords-a-Leaping"
                , "eleven Pipers Piping"
                , "twelve Drummers Drumming" ]

toString 1 = "first"
toString 2 = "second"
toString 3 = "third"
toString 4 = "fourth"
toString 5 = "fifth"
toString 6 = "sixth"
toString 7 = "seventh"
toString 8 = "eighth"
toString 9 = "ninth"
toString 10 = "tenth"
toString 11 = "eleventh"
toString 12 = "twelfth"
toString _ = error "illegal day"
