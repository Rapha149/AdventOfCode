module Years.Year2026.Day01 (part1, part2) where

import Util.Util
import Data.List.Extra

part1 :: Solution
part1 = V . product . map hd . takeEnd 3 . sortOn length . group . sort . map read

part2 :: Solution
part2 = V . product . map hd . take 3 . sortOn length . group . sort . map read
