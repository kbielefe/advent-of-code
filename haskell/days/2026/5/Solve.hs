module Solve where

import Parse
import Data.IntSet (IntSet, delete, empty, insert, member, elems, difference, fromList)
import Debug.Trace
import Numeric (showOct)
import qualified Data.IntSet as IntSet

press :: Int -> Button -> Int
press 0 (Append x) = x
press d (Append x) = d*10+x
press d (Mul x) = d*x
press d (Div x) = d `div` x
press d (Replace x y) = read $ map (\c -> if x == c then y else c) $ show d
press d Oct = read $ showOct d []
press 0 Bksp = 0
press d Bksp = d `div` 10

dfs :: (Int -> IntSet) -> Int -> Int -> IntSet -> IntSet
dfs getNeighbors maxDepth current visited =
    IntSet.foldl' visitNeighbor visited unvisitedNeighbors where
        unvisitedNeighbors = difference (getNeighbors current) visited
        visitNeighbor visited neighbor = if maxDepth == 0 then visited else
            dfs getNeighbors (maxDepth - 1) neighbor $ insert neighbor visited

nextDisplays :: [Button] -> Int -> IntSet
nextDisplays buttons display = delete display $ fromList $ map (press display) buttons

answer :: Int -> [Button] -> Int
answer maxDepth buttons = sum $ elems $ dfs (nextDisplays buttons) maxDepth 0 empty

part1 :: [Button] -> Int
part1 = answer 3

part2 :: [Button] -> Int
part2 _ = 0
