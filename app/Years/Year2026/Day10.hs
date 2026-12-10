module Years.Year2026.Day10 (part1, part2) where

import Util.Util
import Data.List.Extra
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.PQueue.Prio.Min (MinPQueue((:<)))
import qualified Data.PQueue.Prio.Min as PQ

type Region = Map Vec Char

bfs :: Region -> Set Vec -> Set Vec -> Int
bfs region seen curr | any ((== 'S') . (region Map.!)) curr = 0
                      | otherwise = 1 + bfs region seen' next
    where seen' = Set.union seen curr
          next = foldr (Set.union . neighbors) Set.empty curr Set.\\ seen'
          neighbors (r, c) = Set.fromList [p | p <- [(r - 1, c), (r, c + 1), (r + 1, c), (r, c - 1)],
                                               Just x <- [region Map.!? p], x /= '#']

solveRegion1 :: [String] -> Int
solveRegion1 input = sum $ map (\r -> bfs region (Set.singleton r) (Set.singleton r)) robots
    where region = Map.fromList [((r, c), x) | (r, row) <- zip [0..] input, (c, x) <- zip [0..] row]
          robots = Map.keys $ Map.filter (== '@') region

part1 :: Solution
part1 = V . product . map solveRegion1 . splitOn [""]


findShelter :: Region -> Set Vec -> Set Vec -> Vec
findShelter region seen curr = case find ((== 'S') . (region Map.!)) curr of
                                    Just p -> p
                                    Nothing -> findShelter region seen' next
    where seen' = Set.union seen curr
          next = foldr (Set.union . neighbors) Set.empty curr Set.\\ seen'
          neighbors (r, c) = Set.fromList [p | p <- [(r - 1, c), (r, c + 1), (r + 1, c), (r, c - 1)],
                                               Just x <- [region Map.!? p], x /= '#']

findDistances :: Region -> Int -> Map Vec Int -> Set Vec -> Map Vec Int
findDistances region d dist curr | null curr = dist
                                 | otherwise = findDistances region (d + 1) dist' next
    where dist' = Map.fromSet (const d) curr `Map.union` dist
          next = foldr (Set.union . neighbors) Set.empty curr Set.\\ Map.keysSet dist'
          neighbors (r, c) = Set.fromList [p | p <- [(r - 1, c), (r, c + 1), (r + 1, c), (r, c - 1)],
              Just x <- [region Map.!? p], x /= '#']

heuristic :: [Map Vec Int] -> [Vec] -> Int
heuristic = maximum .: zipWith (Map.!)

aStar :: Region -> [Map Vec Int] -> Map [Vec] Int -> MinPQueue (Int, Int) [Vec] -> Int
aStar _ _ _ PQ.Empty = error "No path found."
aStar region dist best (((h, n), robots) :< rest) | best Map.!? robots /= Just n = aStar region dist best rest
                                                  | h - n == 0 = n
                                                  | otherwise = uncurry (aStar region dist) $ foldr add (best, rest) next
    where move (dr, dc) (r, c) = let m = (r + dr, c + dc)
                                 in case region Map.!? m of
                                         Just x | x /= '#' -> m
                                         _ -> (r, c)
          next = [rs | dir <- [(-1, 0), (0, 1), (1, 0), (0, -1)], let rs = map (move dir) robots, robots /= rs]
          add rs (costs, q) | maybe False (<= n + 1) (costs Map.!? rs) = (costs, q)
                            | otherwise = (Map.insert rs (n + 1) costs, PQ.insert (n + 1 + heuristic dist rs, n + 1) rs q)

solveRegion2 :: [String] -> Int
solveRegion2 input = aStar region dist (Map.singleton robots 0) (PQ.singleton (heuristic dist robots, 0) robots)
    where region = Map.fromList [((r, c), x) | (r, row) <- zip [0..] input, (c, x) <- zip [0..] row]
          robots = Map.keys $ Map.filter (== '@') region
          shelters = map (\r -> findShelter region (Set.singleton r) (Set.singleton r)) robots
          dist = map (findDistances region 0 Map.empty . Set.singleton) shelters

part2 :: Solution
part2 = V . product . map solveRegion2 . splitOn [""]
