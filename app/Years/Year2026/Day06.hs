module Years.Year2026.Day06 (part1, part2) where

import Util.Util
import Data.List.Extra
import Data.IntSet (IntSet)
import qualified Data.IntSet as IS
import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IM

type Graph = IntMap IntSet

build :: [String] -> Graph
build [] = IM.empty
build (l:ls) = IM.unionWith IS.union g $ build ls
    where [[a], bs] = map (map read . splitOn ",") $ splitOn "-" l
          g = IM.insert a (IS.fromList bs) $ IM.fromList $ map (, IS.singleton a) bs

getCorners :: Graph -> [Int]
getCorners = IM.keys . IM.filter ((== 2) . IS.size)

goNSteps :: Graph -> Int -> IntSet -> IntSet -> IntSet
goNSteps _ 0 _ cur = cur
goNSteps g n seen cur = goNSteps g (n - 1) (IS.union seen cur) next
    where next = IS.foldr (IS.union . (g IM.!)) IS.empty cur IS.\\ seen

part1 :: Solution
part1 input = case IS.toList middle of
                   [m] -> V m
                   [] -> Error "No middle element found."
                   _ -> Error "More than one middle element found."
    where g = build input
          n = round $ sqrt (fromIntegral (length g) :: Double)
          middle = foldr1 IS.intersection $ map (goNSteps g (n - 1) IS.empty . IS.singleton) $ getCorners g


getDistances :: Graph -> Int -> IntSet -> IntSet -> IntMap Int
getDistances g d seen cur | seen == seen' = IM.empty
                          | otherwise = IM.union (IM.fromSet (const d) cur) $ getDistances g (d + 1) seen' next
    where seen' = IS.union seen cur
          next = IS.foldr (IS.union . (g IM.!)) IS.empty cur IS.\\ seen

part2 :: Solution
part2 input = case candidates of
                   [(x, y)] -> Msg $ show x <> "," <> show y
                   []       -> Error "No orientation matches lights 1, 2, and 3."
                   _        -> Error "More than one orientation matches."
    where g = build input
          n = round $ sqrt (fromIntegral (length g) :: Double)
          ((x1, y1), coords2, coords3, target) = case IM.size g of
                                                      9 -> ((11, 20), (10, 22), (12, 20), 7)
                                                      _ -> ((47, 30), (29, 59), (56, 35), 2026)
          (c0:cs) = getCorners g
          d0 = distancesFrom c0
          [cx, cy] = [c | c <- cs, d0 IM.! c == n - 1]
          [dx, dy] = map distancesFrom [cx, cy]
          orientations = [(swap, sx, sy) | swap <- [False, True], sx <- [-1, 1], sy <- [-1, 1]]
          candidates = [place o target | o <- orientations, place o 2 == coords2, place o 3 == coords3]

          distancesFrom :: Int -> IntMap Int
          distancesFrom = getDistances g 0 IS.empty . IS.singleton
          local :: Int -> Vec
          local i = let a = d0 IM.! i
                        b = dx IM.! i
                        c = dy IM.! i
                    in ((a - b + n - 1) `div` 2, (a - c + n - 1) `div` 2)
          transform :: (Bool, Int, Int) -> Vec -> Vec
          transform (swap, sx, sy) (u, v) = let (a, b) = if swap then (v, u) else (u, v)
                                            in (sx * a, sy * b)
          place :: (Bool, Int, Int) -> Int -> Vec
          place orientation i = let (u1, v1) = transform orientation (local 1)
                                    (u, v) = transform orientation (local i)
                                in (x1 + u - u1, y1 + v - v1)
