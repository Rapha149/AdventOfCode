module Years.Year2026.Day05 (part1, part2) where

import Util.Util
import Data.Tuple.Extra
import Text.Regex.PCRE
import Numeric
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Sequence (Seq)
import qualified Data.Sequence as Seq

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

pressButtons :: (Int -> Int -> Bool) -> [Button] -> Set Int
pressButtons stop bs = press (Seq.singleton (0, 0)) (Set.singleton 0)
    where press :: Seq (Int, Int) -> Set Int -> Set Int
          press Seq.Empty seen = seen
          press ((d, x) Seq.:<| xs) seen = let new = [y | b <- bs, let y = b x, x /= y, not $ stop (d + 1) y, Set.notMember y seen]
                                           in press (foldr (flip (Seq.|>) . (d + 1,)) xs new) (foldr Set.insert seen new)

part1 :: Solution
part1 = V . sum . pressButtons (\d _ -> d > 3) . map parseButton . words . hd

part2 :: Solution
part2 = V . sum . pressButtons (\_ x -> length (show x) > 4) . map parseButton . words . hd
