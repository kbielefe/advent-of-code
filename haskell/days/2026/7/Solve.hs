module Solve where

import Parse
import AoC.Graph (toposort, reachable)
import Data.Maybe (fromJust)
import Data.Tuple (swap)
import qualified Data.HashSet      as HS
import qualified Data.HashMap.Lazy as HM
import Debug.Trace

reachableFrom :: String -> HM.HashMap String Instr -> HS.HashSet String
reachableFrom from input = reachable neighbors from where
    neighbors n = HS.fromList $ maybe [] deps $ HM.lookup n input

deps :: Instr -> [String]
deps (At _ _)       = []
deps (Offset _ _ x) = [x]
deps (Between x y)  = [x, y]

shovelTopo :: HM.HashMap String [String] -> [String]
shovelTopo input = toposort inDegreeZero removeNodes input where
    inDegreeZero graph = keys `HS.difference` values where
        keys = HS.fromList $ HM.keys graph
        values = HS.fromList $ concat $ HM.elems graph
    removeNodes graph nodes = HS.foldl' (flip HM.delete) graph nodes

calculate :: HM.HashMap String Instr -> HM.HashMap String (Int, Int) -> String -> HM.HashMap String (Int, Int)
calculate instructions values node = case HM.lookup node instructions of
    Just (At x y)          -> HM.insert node (x, y) values
    Just (Offset x y from) -> HM.insert node withOffset values where
        (fx, fy) = fromJust $ HM.lookup from values
        withOffset = (fx + x, fy + y)
    Just (Between a b)     -> HM.insert node value values where
        between x y = (x + y) `div` 2
        value = (between ax bx, between ay by)
        (ax, ay) = fromJust $ HM.lookup a values
        (bx, by) = fromJust $ HM.lookup b values
    Nothing -> traceShow (node, values) values

answer :: String -> Input -> String
answer from input = format $ HM.lookup from values where
    format (Just (x, y)) = (show x) ++ "," ++ (show y)
    format Nothing = "Nothing"
    values = foldl' (calculate inputMap) HM.empty topo
    topo = shovelTopo reverseMap
    inputMap = HM.fromList input
    reachableNodes = reachableFrom from $ inputMap
    reachableInputMap = HM.filterWithKey inReachableNodes inputMap
    inReachableNodes k _ = HS.member k reachableNodes
    reverseMap = HM.fromListWith (++) $ (from, []) : (concatMap reverseDeps (HM.toList reachableInputMap))
    reverseDeps (name, instr) = map (,[name]) $ deps instr

part1 :: Input -> String
part1 = answer "SHOVEL"

part2 :: Input -> String
part2 = answer "X"
