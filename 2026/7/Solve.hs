module Solve where

import Parse
import Data.List (nub)
import Data.Maybe (fromJust)
import Math.LinearEquationSolver (Solver(Z3), solveIntegerLinearEqs)
import qualified Data.HashMap.Lazy as HM

type Loc = String

main :: IO ()
main = do
    raw <- getContents
    let input = parse raw
    result <- part1 input
    putStrLn result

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

params :: HM.HashMap Loc Int -> Input -> ([[Integer]], [Integer], [Integer])
params locs input = (xyCoeffs, xResults, yResults) where
    allResults = results input
    xResults = map toInteger $ map fst allResults
    yResults = map toInteger $ map snd allResults
    xyCoeffs = map (map toInteger) $ map (sparse locs (HM.size locs)) (coeffs input)

solutionsToString :: Maybe Int -> Maybe [Integer] -> Maybe [Integer] -> String
solutionsToString ix xs ys = fromJust $ do
    x <- xs
    y <- ys
    i <- ix
    let xAnswer = x !! i
    let yAnswer = y !! i
    return $ (show xAnswer) ++ "," ++ (show yAnswer)

answer :: Loc -> Input -> IO String
answer loc input = do
    let locs = allLocations input
    let resultIndex = HM.lookup loc locs
    let (xyCoeffs, xResults, yResults) = params locs input
    xSolution <- solveIntegerLinearEqs Z3 xyCoeffs xResults
    ySolution <- solveIntegerLinearEqs Z3 xyCoeffs yResults
    return $ solutionsToString resultIndex xSolution ySolution

part1 :: Input -> IO String
part1 = answer "SHOVEL"

part2 :: Input -> IO String
part2 = answer "X"
