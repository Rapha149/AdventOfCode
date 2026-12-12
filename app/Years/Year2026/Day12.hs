module Years.Year2026.Day12 (part1) where

import Util.Util
import Data.List.Extra
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.PQueue.Prio.Min (MinPQueue((:<)))
import qualified Data.PQueue.Prio.Min as PQ

type RecursiveGrid = Map Vec Char
type MundaneGrid = Set Vec

data Dir = North | East | South | West deriving (Show, Eq, Ord, Enum)
type Distances = Map (Dir, Dir) Int

parse :: [String] -> Map Char (RecursiveGrid, MundaneGrid)
parse = Map.fromList . map (parse' . splitOn [""]) . splitOn ["", ""]
    where parse' :: [[String]] -> (Char, (RecursiveGrid, MundaneGrid))
          parse' [[title], recursive, mundane] = let ["Room", ['"',t,'"',':']] = words title
                                                     recursiveGrid = Map.fromList [((r, c), x) | (r, row) <- zip [0..] recursive, (c, x) <- zip [0..] row]
                                                     mundaneGrid = Set.fromList [(r, c) | (r, row) <- zip [0..] mundane, (c, '.') <- zip [0..] row]
                                                 in (t, (recursiveGrid, mundaneGrid))
          parse' _ = error "Invalid input."

dirs :: [Dir]
dirs = enumFrom North

opposite :: Dir -> Dir
opposite dir = toEnum $ (fromEnum dir + 2) `mod` 4

move :: Dir -> Vec -> Vec
move North (r, c) = (r - 1, c)
move East (r, c) = (r, c + 1)
move South (r, c) = (r + 1, c)
move West (r, c) = (r, c - 1)

getEdgeMiddle :: Int -> Dir -> Vec
getEdgeMiddle size North = (0, size `div` 2)
getEdgeMiddle size East = (size `div` 2, size - 1)
getEdgeMiddle size South = (size - 1, size `div` 2)
getEdgeMiddle size West = (size `div` 2, 0)

mundaneDist :: Int -> MundaneGrid -> Distances
mundaneDist size grid = Map.fromList [((a, b), d) | (a:bs) <- tails dirs, b <- bs, Just d <- [bfs (getEdgeMiddle size b) Set.empty (Set.singleton $ getEdgeMiddle size a)]]
    where bfs :: Vec -> Set Vec -> Set Vec -> Maybe Int
          bfs target seen curr | Set.null curr = Nothing
                               | Set.member target curr = Just 0
                               | otherwise = let seen' = Set.union seen curr
                                             in (+1) <$> bfs target seen' (foldr (Set.union . getNext) Set.empty curr Set.\\ seen')
          getNext p = Set.fromList [n | d <- dirs, let n = move d p, Set.member n grid]

recursiveDist :: Int -> Map Char Distances -> RecursiveGrid -> Distances
recursiveDist size dist grid = Map.fromList [
            ((a, b), d) |
            (a:bs) <- tails dirs, b <- bs,
            Just d <- [dijkstra (getEdgeMiddle size b, b) Set.empty (PQ.singleton 0 (getEdgeMiddle size a, a))]
        ]
    where dijkstra :: (Vec, Dir) -> Set (Vec, Dir) -> MinPQueue Int (Vec, Dir) -> Maybe Int
          dijkstra _ _ PQ.Empty = Nothing
          dijkstra target seen ((i, (p, d)) :< rest)
              | p == fst target, Just j <- getDist p d $ snd target = Just $ i + j
              | otherwise = let next = [(i + j + 1, (n, d'')) | d' <- dirs, let n = move d' p, let d'' = opposite d',
                                        Set.notMember (n, d'') seen, Map.member n grid, Just j <- [getDist p d d']]
                            in dijkstra target (Set.insert (p, d) seen) (foldr (:<) rest next)
          getDist :: Vec -> Dir -> Dir -> Maybe Int
          getDist p d d' = let dp = if fromEnum d < fromEnum d' then (d, d') else (d', d)
                           in dist Map.! (grid Map.! p) Map.!? dp

part1 :: Solution
part1 input = V $ finalDist Map.! 'T' Map.! (East, West)
    where grids = parse input
          size = round $ sqrt (fromIntegral (length $ fst $ hd $ Map.elems grids) :: Double)
          initDist = mundaneDist size . snd <$> grids
          finalDist = iterate (\dist -> recursiveDist size dist . fst <$> grids) initDist !! 9
