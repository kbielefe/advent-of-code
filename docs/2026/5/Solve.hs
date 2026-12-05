module Solve where

import Parse
import Numeric (showOct)
import Data.Sequence (Seq (..), (><))
import qualified Data.Sequence as Seq
import Data.IntSet (IntSet)
import qualified Data.IntSet as IntSet

type Display = Int
type Depth = Int
type Queue = Seq (Depth, Display)

press :: Display -> Button -> Display
press 0 (Append x) = x
press d (Append x) = d*10+x
press d (Mul x) = d*x
press d (Div x) = d `div` x
press d (Replace x y) = read $ map (\c -> if x == c then y else c) $ show d
press d Oct = read $ showOct d []
press 0 Bksp = 0
press d Bksp = d `div` 10

bfs :: (Display -> IntSet) -> Maybe Depth -> Queue -> IntSet -> IntSet
bfs getNeighbors maxDepth queue visited = case queue of
    rest :|> (depth, display) -> bfs getNeighbors maxDepth newQueue newVisited where
        newVisited = IntSet.insert display visited
        newNeighborsQueue = fmap ((depth + 1) ,) $ Seq.fromList $ IntSet.elems newNeighbors
        newNeighbors = IntSet.difference (getNeighbors display) newVisited
        newQueue = if maybe True (depth <) maxDepth then newNeighborsQueue >< rest else rest
    otherwise -> visited

clamp :: Display -> Button -> Display
clamp x button = if result > 9999 then x else result where
    result = press x button

nextDisplays :: [Button] -> Display -> IntSet
nextDisplays buttons display = IntSet.delete display $ IntSet.fromList $ map (clamp display) buttons

answer :: Maybe Depth -> [Button] -> Int
answer maxDepth buttons = sum $ IntSet.elems $ bfs (nextDisplays buttons) maxDepth (Seq.singleton (0, 0)) IntSet.empty

part1 :: [Button] -> Int
part1 = answer (Just 3)

part2 :: [Button] -> Int
part2 = answer Nothing
