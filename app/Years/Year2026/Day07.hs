module Years.Year2026.Day07 (part1, part2) where

import Util.Util
import Data.List.Extra
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map

data Instruction = Absolute Int Int | Relative String Int Int | Between String String
type Instructions = Map String Instruction

parse :: [String] -> Instructions
parse [] = Map.empty
parse (l:ls) = Map.insert name instr $ parse ls
    where (name:"is":ws) = words l
          instr = case ws of
                       ["at", pos] -> uncurry Absolute $ pair $ map read $ splitOn "," pos
                       [pos, "from", rel] -> uncurry (Relative rel) $ pair $ map (read . delete '+') $ splitOn "," pos
                       ["between", a, "and", b] -> Between a b
                       _ -> error "Invalid location."

resolve :: Instructions -> String -> Vec
resolve instructions name = case instructions Map.! name of
                                 Absolute x y -> (x, y)
                                 Relative rel dx dy -> onBoth (+) (dx, dy) $ resolve instructions rel
                                 Between a b -> onBoth ((`div` 2) .: (+)) (resolve instructions a) (resolve instructions b)

part1 :: Solution
part1 input = Msg $ show x <> "," <> show y
    where (x, y) = resolve (parse input) "SHOVEL"

part2 :: Solution
part2 = undefined
