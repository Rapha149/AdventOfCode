module Years.Year2026.Day05 (part1, part2) where

import Util.Util
import Data.Tuple.Extra
import Text.Regex.PCRE
import Numeric
import Data.IntSet (IntSet)
import qualified Data.IntSet as IS

type Button = Int -> Int

buttons :: [(String, [String] -> Button)]
buttons = map (first (\p -> "^\\[" <> p <> "\\]$")) [
        ("(\\d)", \[x] -> read . (<> x) . show),
        ("\\*(\\d)", \[x] -> (* read x)),
        ("/(\\d)", \[x] -> (`div` read x)),
        ("(\\d)->(\\d)", \[[x], [y]] -> read . map (\c -> if c == x then y else c) . show),
        ("oct", \[] -> read . (`showOct` "")),
        ("bksp", \[] x -> let s = show x in if length s == 1 then 0 else read $ ini s)
    ]

parseButton :: String -> Button
parseButton b = parse buttons
    where parse :: [(String, [String] -> Button)] -> Button
          parse [] = error "Invalid button."
          parse ((p, f):ps) = case b =~ p :: [[String]] of
                                   [_:gs] -> f gs
                                   _ -> parse ps

pressButtons :: Maybe Int -> Maybe Int -> [Button] -> [Int]
pressButtons maxDepth maxButton bs = IS.toList $ press 0 (IS.singleton 0)
    where press :: Int -> IntSet -> IntSet
          press d seen | maybe False (d >=) maxDepth = seen
                       | otherwise = let seen' = foldr IS.insert seen [y | x <- IS.toList seen, b <- bs, let y = b x, maybe True (y <=) maxButton]
                                     in if seen == seen' then seen else press (d + 1) seen'

part1 :: Solution
part1 = V . sum . pressButtons (Just 3) Nothing . map parseButton . words . hd

part2 :: Solution
part2 = V . sum . pressButtons Nothing (Just 9999) . map parseButton . words . hd
