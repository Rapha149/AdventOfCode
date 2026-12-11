module Years.Year2026.Day11 (part1, part2) where

import Util.Util

data Condition = Unconditional | LessThan Int | GreaterThan Int
type Instruction = (Int -> Int, Int -> Int, Condition)

parse :: String -> Instruction
parse line = case words line of
                  ("acc":"=":"acc":"+":x:cond) -> (\acc -> acc + read x, \prev -> prev - read x, parseCond cond)
                  ("acc":"=":x:"-":"acc":cond) -> (\acc -> read x - acc, \prev -> read x - prev, parseCond cond)
                  _ -> error "Invalid instruction."
    where parseCond [] = Unconditional
          parseCond ["if", "acc", "<", y] = LessThan $ read y
          parseCond ["if", "acc", ">", y] = GreaterThan $ read y
          parseCond _ = error "Invalid condition."

check :: Condition -> Int -> Bool
check Unconditional _ = True
check (LessThan y) x = x < y
check (GreaterThan y) x = x > y

part1 :: Solution
part1 = V . foldl' (\x (f, _, cond) -> if check cond x then f x else x) 2026 . map parse


type Counts = (Int, Int -> Int)

reverseStep :: Counts -> Instruction -> Counts
reverseStep (n, p) (f, inv, cond) =
    let c = f 0
    in case (inv 0 > inv 1, cond) of

            (False, Unconditional) -> (n, \t -> p (t + c))

            (True, Unconditional) -> (n, \t -> n - p (c - t - 1))

            (False, LessThan y) ->
                let skipped = p (y - 1)
                    running = p (y - 1 + c)
                    newTotal = n - skipped + running
                in (newTotal, \t ->
                    if t < y
                       then p (t + c)
                       else p t - skipped + running)

            (True, LessThan y) ->
                let skipped = p (y - 1)
                    running = n - p (c - y)
                    newTotal = n - skipped + running
                in (newTotal, \t ->
                    if t < y
                       then n - p (c - t - 1)
                       else p t - skipped + running)

            (False, GreaterThan y) ->
                let skipped = p y
                    boundary = p (y + c)
                    newTotal = skipped + n - boundary
                in (newTotal, \t ->
                    if t <= y
                       then p t
                       else skipped + p (t + c) - boundary)

            (True, GreaterThan y) ->
                let skipped = p y
                    running = p (c - y - 1)
                    newTotal = skipped + running
                in (newTotal, \t ->
                    if t <= y
                       then p t
                       else skipped + running - p (c - t - 1))

part2 :: Solution
part2 = V . fst . foldl' reverseStep (1, \t -> if t < 2026 then 0 else 1) . reverse . map parse
