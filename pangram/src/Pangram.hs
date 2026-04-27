module Pangram (isPangram) where
import Data.List (sort, isSubsequenceOf)
import Data.Char (toLower)

isPangram :: String -> Bool
isPangram text = isSubsequenceOf ['a'..'z'] $ sort $ map toLower text

-- isPangram text = all (`elem` map toLower text) ['a'..'z']
