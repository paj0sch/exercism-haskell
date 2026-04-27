module SecretHandshake (handshake) where

handshake :: Int -> [String]
handshake n = 
  if length bools == 5
    then reverse result
    else result 
  where bools = reverse $ fromDecimal n
        instructions = ["wink","double blink","close your eyes","jump"]
        result = concat $ zipWith apply bools instructions

apply 1 x = [x]
apply 0 _ = []


fromDecimal :: Int -> [Int]
fromDecimal 0 = [0]
fromDecimal n = go n []
  where go 0 r = r
        go k rs = go (div k 2) (mod k 2:rs)
