module Years.Year2026.Day08 (part1, part2) where

import Util.Util

getCharAt :: String -> Int -> Int -> Char
getCharAt seed n i | i < n = seed !! i
                   | otherwise = getCharAt seed n (2 * step - 2 - j)
    where step = floor $ (1 + sqrt (1 + 8 * (fromIntegral i - fromIntegral n)) :: Double) / 2
          j = i - n - step * (step - 1) `div` 2

part1 :: Solution
part1 [inputSeed, inputStart, inputLen] = Msg $ map (getCharAt seed n) [start..start+len-1]
    where seed = lst $ words inputSeed
          n = length seed
          start = read (lst $ words inputStart) - 1
          len = read $ lst $ words inputLen
part1 _ = Error "Invalid input."

part2 :: Solution
part2 [inputSeed, inputStart, inputLen] = Msg $ map (getCharAt seed n) [start..start+len-1]
    where seed = lst $ words inputSeed
          n = length seed
          start = read (lst $ words inputStart) - 1 + 100000000000000
          len = read $ lst $ words inputLen
part2 _ = Error "Invalid input."
