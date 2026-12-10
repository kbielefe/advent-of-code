module Solve where

import Parse
import AoC.Graph (toposort)
import Control.Applicative (asum)
import Control.Monad (join)
import Data.Maybe (fromMaybe, fromJust)
import qualified Data.HashSet      as HS
import qualified Data.HashMap.Lazy as HM
import Debug.Trace

type Instructions = HM.HashMap String [Instr]
type Result = Maybe (Int, Int)
type Results = HM.HashMap String Result

normalizeInput :: Input -> Instructions
normalizeInput input = HM.fromListWith (++) locations where
    locations = concatMap location input
    location (from, At x y) = [(from, [At x y])]
    location (from, Offset x y to) = [(from, [Offset x y to]), (to, [Offset (negate x) (negate y) from])]
    location (from, Between a b) = [(from, [Between a b]), (a, [Twice b from]), (b, [Twice a from])]

calculateInstr :: Results -> Instructions -> Instr -> Result
calculateInstr results instructions instr = traceShow (instr, result) result where
    result = case instr of
        At x y ->
            Just (x, y)
        Offset x y to -> do
            (toX, toY) <- join $ HM.lookup to results
            return (toX + x, toY + y)
        Between a b -> do
            (ax, ay) <- join $ HM.lookup a results
            (bx, by) <- join $ HM.lookup b results
            return ((ax + bx) `div` 2, (ay + by) `div` 2)
        Twice a b -> do
            (ax, ay) <- join $ HM.lookup a results
            (bx, by) <- join $ HM.lookup b results
            return (2 * bx - ax, 2 * by - ay)

calculate :: Results -> Instructions -> String -> Result
calculate results instructions from = do
    instrs <- HM.lookup from instructions
    result <- asum $ map (calculateInstr results instructions) instrs
    return result

format :: Result -> String
format (Just (x, y)) = (show x) ++ "," ++ (show y)
format Nothing = "No solution found"

neighbors :: Instructions -> String -> HS.HashSet String
neighbors instructions node = HS.fromList $ concatMap toNode $ fromMaybe [] $ HM.lookup node instructions where
    toNode (At _ _)       = []
    toNode (Offset _ _ a) = [a]
    toNode (Between a b)  = [a, b]
    toNode (Twice a b)    = [a, b]

solve :: Instructions -> Results -> String -> Results
solve instructions results node = HM.insert node result results where
    result = calculate results instructions node

answer :: String -> Input -> String
answer from input = format $ join $ HM.lookup from $ foldl' (solve instructions) HM.empty solveOrder where
    instructions = normalizeInput input
    solveOrder = toposort (neighbors instructions) from

part1 :: Input -> String
part1 = answer "SHOVEL"

part2 :: Input -> String
part2 = answer "X"
