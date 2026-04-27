{-# LANGUAGE TupleSections #-}
module ETL (transform) where

import Data.Map (Map, union, empty, foldrWithKey, fromList)
import Data.Char (toLower)

transform :: Map a String -> Map Char a
transform = foldrWithKey fun empty


fun :: a -> [Char] -> Map Char a -> Map Char a
fun val str m = union m $ fromList $ map ((,val) . toLower) str
