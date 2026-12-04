module Solve where

import Parse
import Data.Set (elems, member)
import Data.List (sort)
import Data.Containers.ListUtils (nubOrd)

type Square = [(Int, Int)]

answer :: Input -> [Square]
answer trees = nubOrd treeSquares where
  sides = [(x, y) | x <- elems trees, y <- elems trees, x < y]
  squares ((x1, y1), (x2, y2)) = sort [(x1, y1), (x2, y2), (x1 + dy, y1 - dx), (x2 + dy, y2 - dx)] where
    dx = x2 - x1
    dy = y2 - y1
  allTrees = all $ flip member trees
  treeSquares = filter allTrees $ map squares sides

aligned :: (Square -> Bool)
aligned (x : y : _) = fst x == fst y

part1 :: Input -> Int
part1 = length . filter aligned . answer

part2 :: Input -> Int
part2 = length . answer
