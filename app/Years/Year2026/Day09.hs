module Years.Year2026.Day09 (part1, part2) where

import Util.Util
import Data.List.Extra
import Data.Maybe
import Data.Tuple.Extra
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.PSQueue (PSQ, Binding((:->)))
import qualified Data.PSQueue as PSQ

data Prio = Prio Int Int deriving (Show, Eq)
instance Ord Prio where
    compare (Prio a b) (Prio c d) = compare (min (2 - a) (b - 2), a, b) (min (2 - c) (d - 2), c, d)

possibleDirections :: Bool -> Map Vec Char -> Vec -> [Bool]
possibleDirections includeDot grid (r, c) = [x `elem` valid || (includeDot && x == '.') |
    (n, valid) <- [((r - 1, c), "|F7"), ((r, c + 1), "-7J"), ((r + 1, c), "|LJ"), ((r, c - 1), "-FL")],
    let x = Map.findWithDefault '#' n grid]

initQueue :: Map Vec Char -> PSQ Vec Prio
initQueue grid = PSQ.fromList [p PSQ.:-> Prio placed possible | (p, '.') <- Map.toList grid,
                               let placed = length $ filter id $ possibleDirections False grid p,
                               let possible = length $ filter id $ possibleDirections True grid p]

increasePlaced, decreasePossible :: Prio -> Prio
increasePlaced (Prio a b) = Prio (a + 1) b
decreasePossible (Prio a b) = Prio a (b - 1)

place :: PSQ Vec Prio -> Map Vec Char -> Vec -> Char -> (PSQ Vec Prio, Map Vec Char)
place q grid (r, c) x = (q', Map.insert (r, c) x grid)
    where neighbors = map (second (elem x)) [((r - 1, c), "|LJ"), ((r, c + 1), "-FL"), ((r + 1, c), "|F7"), ((r, c - 1), "-7J")]
          q' = foldr (\(n, b) -> PSQ.adjust (if b then increasePlaced else decreasePossible) n) q neighbors

resolve :: PSQ Vec Prio -> Map Vec Char -> Map Vec Char
resolve q grid | PSQ.null q || (placed < 2 && possible > 2) = grid
               | otherwise = uncurry resolve $ place rest grid p x
    where Just (p :-> (Prio placed possible), rest) = PSQ.minView q
          x = case possibleDirections (placed < 2) grid p of
                   [True, False, True, False] -> '|'
                   [False, True, False, True] -> '-'
                   [False, True, True, False] -> 'F'
                   [False, False, True, True] -> '7'
                   [True, True, False, False] -> 'L'
                   [True, False, False, True] -> 'J'
                   _ -> error "Unexpected number of possible directions."

printTime :: Vec -> Char -> Int
printTime (r, c) x = (1 + r + 1000 * c) * case x of
                                               '|' -> 2
                                               '-' -> 3
                                               'F' -> 5
                                               '7' -> 7
                                               'L' -> 11
                                               'J' -> 13
                                               _ -> 0

part1 :: Solution
part1 input = V $ sum $ Map.mapWithKey printTime $ resolve (initQueue grid) grid
    where grid = Map.fromList [((r, c), x) | (r, row) <- zip [0..] input, (c, x) <- zip [0..] row]


getLoopSize :: Map Vec Char -> Vec -> Maybe Vec -> Vec -> Maybe Int
getLoopSize grid start prev curr@(r, c) | x == '.' = Nothing
                                        | isJust prev && curr == start = Just 0
                                        | otherwise = (+1) <$> getLoopSize grid start (Just curr) (if Just n1 == prev then n2 else n1)
    where x = grid Map.! curr
          (n1, n2) = case x of
                          '|' -> ((r - 1, c), (r + 1, c))
                          '-' -> ((r, c + 1), (r, c - 1))
                          'F' -> ((r, c + 1), (r + 1, c))
                          '7' -> ((r + 1, c), (r, c - 1))
                          'L' -> ((r - 1, c), (r, c + 1))
                          'J' -> ((r - 1, c), (r, c - 1))
                          _ -> error "Unexpected char."

closeResolve :: PSQ Vec Prio -> Map Vec Char -> Maybe ([Vec], PSQ Vec Prio, Map Vec Char)
closeResolve q grid | PSQ.null q || (placed < 2 && possible > 2) = Just ([], q, grid)
                    | otherwise = first3 (p:) <$> (uncurry closeResolve . place rest grid p =<< lookup (possibleDirections (placed < 2) grid p) shapes)
    where Just (p :-> (Prio placed possible), rest) = PSQ.minView q
          shapes = [
                ([True, False, True, False], '|'),
                ([False, True, False, True], '-'),
                ([False, True, True, False], 'F'),
                ([False, False, True, True], '7'),
                ([True, True, False, False], 'L'),
                ([True, False, False, True], 'J')
            ]

closeLoop :: Int -> PSQ Vec Prio -> Map Vec Char -> Map Vec Char
closeLoop n q grid | PSQ.null q = grid
                   | otherwise = fromMaybe Map.empty $ find (not . Map.null) $ map (uncurry (closeLoop n)) next
    where Just (p PSQ.:-> (Prio placed _), rest) = PSQ.minView q
          directions = possibleDirections (placed < 2) grid p
          next = [
                (q', grid') |
                (x, is) <- [('|', [0, 2]), ('-', [1, 3]), ('F', [1, 2]), ('7', [2, 3]), ('L', [0, 1]), ('J', [0, 3])],
                all (directions !!) is, Just (new, q', grid') <- [uncurry closeResolve $ place rest grid p x],
                all (\p' -> maybe True (== n) $ getLoopSize grid' p' Nothing p') new
            ]

part2 :: Solution
part2 input = V $ sum $ Map.mapWithKey printTime $ closeLoop n (initQueue grid) grid
    where initGrid = Map.fromList [((r, c), x) | (r, row) <- zip [0..] input, (c, x) <- zip [0..] row]
          grid = resolve (initQueue initGrid) initGrid
          n = length $ Map.filter (/= '#') grid
