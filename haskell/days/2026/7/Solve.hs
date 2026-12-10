module Solve where

import Parse
import Control.Applicative (asum)
import Data.Maybe (fromMaybe)
import qualified Data.HashSet      as HS
import qualified Data.HashMap.Lazy as HM
import Debug.Trace

type Instructions = HM.HashMap String [Instr]
type Result = Maybe (Int, Int)
type Visited = HS.HashSet String

normalizeInput :: Input -> Instructions
normalizeInput input = HM.fromListWith (++) locations where
    locations = concatMap location input
    location (from, At x y) = [(from, [At x y])]
    location (from, Offset x y to) = [(from, [Offset x y to]), (to, [Offset (negate x) (negate y) from])]
    location (from, Between a b) = [(from, [Between a b]), (a, [Twice b from]), (b, [Twice a from])]

calculateInstr :: Visited -> Instructions -> Instr -> Result
calculateInstr visited instructions instr = case instr of
    At x y ->
        Just (x, y)
    Offset x y to -> do
        (toX, toY) <- calculate visited instructions to
        return (toX + x, toY + y)
    Between a b -> do
        (ax, ay) <- calculate visited instructions a
        (bx, by) <- calculate visited instructions b
        return ((ax + bx) `div` 2, (ay + by) `div` 2)
    Twice a b -> do
        (ax, ay) <- calculate visited instructions a
        (bx, by) <- calculate visited instructions b
        return (2 * bx - ax, 2 * by - ay)

calculate :: Visited -> Instructions -> String -> Result
calculate visited _ from | HS.member from visited = Nothing
calculate visited instructions from = do
    instrs <- HM.lookup from instructions
    result <- asum $ map (calculateInstr (HS.insert from visited) instructions) instrs
    return result

format :: Result -> String
format (Just (x, y)) = (show x) ++ "," ++ (show y)
format Nothing = "No solution found"

answer :: String -> Input -> String
answer from input = format $ calculate HS.empty instructions from where
    instructions = normalizeInput input

part1 :: Input -> String
part1 = answer "SHOVEL"

part2 :: Input -> String
part2 = answer "X"
