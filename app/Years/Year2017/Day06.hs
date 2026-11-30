module Years.Year2017.Day06 (part1, part2) where

import Util.Util

import Data.Tuple.Extra
import Data.Set (Set)
import qualified Data.Set as Set

redistribute :: [Int] -> [Int]
redistribute banks = [base j + q + if (j - i - 1) `mod` n < r then 1 else 0 | j <- [0..n-1]]
    where n = length banks
          (i, blocks) = foldl1 (\a@(_, x) b@(_, y) -> if x >= y then a else b) $ zip [0..] banks
          (q, r) = blocks `divMod` n
          base j = if i == j then 0 else banks !! j

firstCycle :: Set [Int] -> [Int] -> (Int, [Int])
firstCycle seen banks | banks `Set.member` seen = (0, banks)
                      | otherwise = first (+1) $ firstCycle (Set.insert banks seen) (redistribute banks)

part1 :: Solution
part1 = V . fst . firstCycle Set.empty . map read . words . hd

part2 :: Solution
part2 = V . fst . firstCycle Set.empty . snd . firstCycle Set.empty . map read . words . hd
