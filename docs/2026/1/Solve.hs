module Solve where

import Parse
import Data.List (group, sort, sortOn)

answer :: (Int -> Int) -> Input -> Int
answer f = product . map head . take 3 . sortOn (f . length) . group . sort

part1 :: Input -> Int
part1 = answer negate

part2 :: Input -> Int
part2 = answer id
