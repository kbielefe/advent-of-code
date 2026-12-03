module Solve where

import Parse
import Data.List (sortOn)

distance :: Int -> Int -> Int
distance from to = (to - from - 1) `mod` 6 + 1

part1 :: Input -> Int
part1 input = sum $ zipWith distance (0 : input) input

part2 :: Input -> Int
part2 = part1 . sortOn (negate . distance 0)
