module Years.Year2026.Day07 (part1, part2) where

import Util.Util
import Control.Monad (forM, forM_)
import Data.Ratio
import Data.List.Extra
import Data.Tuple.Extra
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.SBV hiding ((.:))
import Data.SBV.Control

data Instruction = Absolute Int Int | Relative String Int Int | Between String String

parse :: String -> (String, Instruction)
parse l = (name, instr)
    where (name:"is":ws) = words l
          instr = case ws of
                       ["at", pos] -> uncurry Absolute $ pair $ map read $ splitOn "," pos
                       [pos, "from", rel] -> uncurry (Relative rel) $ pair $ map (read . delete '+') $ splitOn "," pos
                       ["between", a, "and", b] -> Between a b
                       _ -> error "Invalid location."

resolve :: Map String Instruction -> String -> Vec
resolve instructions name = case instructions Map.! name of
                                 Absolute x y -> (x, y)
                                 Relative rel dx dy -> onBoth (+) (dx, dy) $ resolve instructions rel
                                 Between a b -> onBoth ((`div` 2) .: (+)) (resolve instructions a) (resolve instructions b)

part1 :: Solution
part1 input = Msg $ show x <> "," <> show y
    where (x, y) = resolve (Map.fromList $ map parse input) "SHOVEL"


references :: Instruction -> [String]
references (Absolute _ _) = []
references (Relative rel _ _) = [rel]
references (Between a b) = [a, b]

allNames :: [(String, Instruction)] -> [String]
allNames instructions = nub $ map fst instructions ++ concatMap (references . snd) instructions

toMaybeInt :: AlgReal -> Maybe Int
toMaybeInt (AlgRational _ r) | denominator r == 1 = Just $ fromInteger $ numerator r
toMaybeInt _ = Nothing

part2 :: Solution
part2 input = IOResult $ runSMT $ do
    let instructions = map parse input
    locations <- Map.fromList <$> forM (zip [0 :: Int ..] $ allNames instructions) (
        \(i, name) -> do
            x <- sReal ("x" <> show i)
            y <- sReal ("y" <> show i)
            pure (name, (x, y)))

    forM_ instructions $ \(name, instruction) -> do
        let (x, y) = locations Map.! name
        case instruction of
             Absolute x1 y1 -> do
                 constrain $ x .== fromIntegral x1
                 constrain $ y .== fromIntegral y1

             Relative rel dx dy -> do
                 let (relX, relY) = locations Map.! rel
                 constrain $ x .== relX + fromIntegral dx
                 constrain $ y .== relY + fromIntegral dy

             Between a b -> do
                 let (ax, ay) = locations Map.! a
                     (bx, by) = locations Map.! b
                 constrain $ 2 * x .== ax + bx
                 constrain $ 2 * y .== ay + by

    query $ do
        result <- checkSat
        case result of
             Sat -> do
                 let (x, y) = locations Map.! "X"
                 x1 <- getValue x
                 y1 <- getValue y
                 pure $ case both toMaybeInt (x1, y1) of
                             (Just i, Just j) -> Msg $ show i <> "," <> show j
                             _ -> Error "The result is not integral."
             Unsat -> pure $ Error "The instructions are inconsistent."
             _ -> pure $ Error "The solver could not determine a solution."
