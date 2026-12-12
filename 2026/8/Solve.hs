{-# LANGUAGE RecordWildCards #-}

module Solve where

import Parse
import Data.List (find)
import Data.Maybe (fromJust)
import Math.NumberTheory.Roots (integerSquareRoot)

main :: IO ()
main = getContents >>= (putStrLn . part1 . parse)

nextTarget :: Int -> Int -> Int
nextTarget seedLength target = step + stepEnd - target where
    step = getStep seedLength target
    stepEnd = step * (step + 1) `div` 2 + seedLength
    stepStart = stepEnd - step + 1

getStep :: Int -> Int -> Int
getStep seedLength target = if estimatedStepEnd < target then estimatedStep + 1 else estimatedStep where
    estimatedStep = (integerSquareRoot (1 + 8 * (target - seedLength)) - 1) `div` 2
    estimatedStepEnd = estimatedStep * (estimatedStep + 1) `div` 2 + seedLength

answer :: Input -> String
answer input@Input {..} = map letterAt [0..(passwordLength - 1)] where
    letterAt offset = seed !! (indexAt offset - 1)
    indexAt offset = fromJust $ find (<=(length seed)) $ targets offset
    targets offset = iterate (nextTarget (length seed)) (passwordStart + offset)
    
part1 :: Input -> String
part1 = answer

part2 :: Input -> String
part2 input@Input {..} = answer input { passwordStart = passwordStart + 100000000000000 }
