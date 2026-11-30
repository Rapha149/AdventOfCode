module Years.Year2017.Day05 (part1, part2) where

import Util.Util

import Data.Sequence (Seq)
import qualified Data.Sequence as Seq

steps :: Bool -> Int -> Seq Int -> Int
steps dec i xs = case xs Seq.!? i of
                      Just a -> 1 + steps dec (i + a) (Seq.adjust (if dec && a >= 3 then subtract 1 else (+1)) i xs)
                      Nothing -> 0

part1 :: Solution
part1 = V . steps False 0 . Seq.fromList . map read

part2 :: Solution
part2 = V . steps True 0 . Seq.fromList . map read
