module Years.Year2026.Day03 (part1, part2) where

import Util.Util
import qualified Data.Set as Set

add, sub :: Vec -> Vec -> Vec
add (r1, c1) (r2, c2) = (r1 + r2, c1 + c2)
sub (r1, c1) (r2, c2) = (r1 - r2, c1 - c2)

count :: (Vec -> Bool) -> (Vec -> Vec) -> [String] -> Int
count valid rotate input = length [() | p <- ps, q <- ps, let v = p `sub` q, valid v, let w = rotate v,
                                        Set.member (add p w) points, Set.member (add q w) points]
    where ps = [(r, c) | (r, row) <- zip [0..] input, (c, '#') <- zip [0..] row]
          points = Set.fromList ps

part1 :: Solution
part1 = V . count (\(dr, dc) -> dr > 0 && dc == 0) (\(dr, _) -> (0, dr))

part2 :: Solution
part2 = V . count (\(dr, dc) -> dr > 0 && dc >= 0) (\(dr, dc) -> (dc, -dr))
