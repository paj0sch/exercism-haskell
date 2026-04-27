module Bob (responseFor) where
import qualified Data.Text as T
import Data.Text (Text)
import Data.Char (isLetter, isUpper)

responseFor :: Text -> Text
responseFor xs
  | onlyWhiteSpace xs = T.pack "Fine. Be that way!"
  | shouted xs =
    if isQuestion xs
      then T.pack "Calm down, I know what I'm doing!"
      else T.pack "Whoa, chill out!"
  | isQuestion xs = T.pack "Sure."
  | otherwise = T.pack "Whatever."

onlyWhiteSpace :: Text -> Bool
onlyWhiteSpace = T.null . T.strip

isQuestion :: Text -> Bool
isQuestion text = (==) '?' $ T.last $ T.strip text

shouted :: Text -> Bool
shouted text = T.any isLetter text && T.all (\x -> not (isLetter x) || isUpper x) text
