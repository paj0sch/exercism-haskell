module ProteinTranslation(proteins) where
import Data.List.Split (chunksOf)

proteins :: String -> Maybe [String]
proteins str = Just $ go $ chunksOf 3 str


go :: [String] -> [String]
go [] = []
go (x:xs) =
  if next /= [] 
    then next : go xs
    else []
  where next = translate x 

translate :: String -> String
translate "AUG" = "Methionine"
translate "UUU" = "Phenylalanine"
translate "UUC" = "Phenylalanine"
translate "UUA" = "Leucine"
translate "UUG" = "Leucine"
translate "UCU" = "Serine"
translate "UCC" = "Serine"
translate "UCA" = "Serine"
translate "UCG" = "Serine"
translate "UAU" = "Tyrosine"
translate "UAC" = "Tyrosine"
translate "UGU" = "Cysteine"
translate "UGC" = "Cysteine"
translate "UGG" = "Tryptophan"
translate _ = []
