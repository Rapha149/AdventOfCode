module Years.Year2026.Day02 (part1, part2) where

import Util.Util
import Data.List

color :: Char -> Int
color 'r' = 0
color 'o' = 1
color 'y' = 2
color 'g' = 3
color 'b' = 4
color 'v' = 5
color _ = error "Unknown color"

step :: Int -> Int -> Int
step a b | b == a = 6
         | a < b = b - a
         | otherwise = b - a + 6

steps :: [Int] -> Int
steps colors = sum $ zipWith step (0:colors) colors

part1 :: Solution
part1 = V . steps . map color . hd

part2 :: Solution
part2 = V . steps . sortOn (\a -> if a == 0 then -6 else -a) . map color . hd
