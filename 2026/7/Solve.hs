module Solve where

import Parse
import Data.List (nub)
import Data.Maybe (fromJust)
import Math.LinearEquationSolver (Solver(Z3), solveIntegerLinearEqs)
import qualified Data.HashMap.Lazy as HM

type Loc = String

main :: IO ()
main = getContents >>= (putStrLn . part1 . parse)

allLocations :: Input -> HM.HashMap Loc Int
allLocations input = HM.fromList $ zip locList [0..] where
    locList = nub $ concatMap locs input
    locs (from, (At _ _))        = [from]
    locs (from, (Offset _ _ to)) = [from, to]
    locs (from, (Between a b))   = [from, a, b]

sparse :: HM.HashMap Loc Int -> Int -> [(Loc, Int)] -> [Int]
sparse locs size params = [HM.findWithDefault 0 i valsByIndex | i <- [0..size-1]] where
    valsByIndex = HM.fromList $ map ivForParam params
    ivForParam (loc, v) = (fromJust $ HM.lookup loc locs, v)

coeffs :: Input -> [[(Loc, Int)]]
coeffs = map f where
    f (from, (At _ _))        = [(from, 1)]
    f (from, (Offset _ _ to)) = [(to, -1), (from, 1)]
    f (from, (Between a b))   = [(a, 1), (b, 1), (from, -2)]

results :: Input -> [(Int, Int)]
results = map f . map snd where
    f (At x y)       = (x, y)
    f (Offset x y _) = (x, y)
    f (Between _ _)  = (0, 0)

answer :: Loc -> Input -> String
answer from input = "" where
    locs = allLocations input
    allResults = results input
    xResults = map fst allResults
    yResults = map snd allResults
    allCoeffs = map (sparse locs) $ coeffs input
    xCoeffs = map (map fst) allCoeffs
    yCoeffs = map (map snd) allCoeffs

part1 :: Input -> String
part1 = answer "SHOVEL"

part2 :: Input -> String
part2 = answer "X"
