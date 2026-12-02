module Solve where

import Parse
import Data.List (elemIndex, sort)
import Data.Maybe (fromJust)

instance Ord Color where
  (<=) x y = elemIndex x sortOrder <= elemIndex y sortOrder where
    sortOrder = parse "rvbgyo"

waypoints :: [Color]
waypoints = cycle $ parse "roygbv"

travel :: [Color] -> [Color] -> Int -> Int
travel _ [] distance = distance
travel points (h : program) distance = travel (drop steps points) program (distance + steps) where
  steps = 1 + (fromJust $ elemIndex h $ drop 1 points)

part1 :: Input -> Int
part1 input = travel waypoints input 0

part2 :: Input -> Int
part2 input = travel waypoints (sort input) 0
