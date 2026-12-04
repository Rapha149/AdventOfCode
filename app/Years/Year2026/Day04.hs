module Years.Year2026.Day04 (part1, part2) where

import Util.Util
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map

getMinLength :: [(Int, Char)] -> Int -> Int -> Int
getMinLength colors len n | n > len = error "No pattern found"
                          | possible colors Map.empty = n
                          | otherwise = getMinLength colors len $ n + 1
    where possible :: [(Int, Char)] -> Map Int Char -> Bool
          possible [] _ = True
          possible ((i,c):cs) m = case m Map.!? (i `mod` n) of
                                       Just c' | c == c' -> possible cs m
                                               | otherwise -> False
                                       Nothing -> possible cs $ Map.insert (i `mod` n) c m

processBarcode :: String -> Int
processBarcode barcode = getMinLength colors (length barcode) 1
    where colors = filter ((/= '?') . snd) $ zip [0..] barcode

part1 :: Solution
part1 = V . sum . map processBarcode

part2 :: Solution
part2 = V . processBarcode . concat
