module Parse where

type Input = [Int]

parse :: String -> Input
parse = map read . words
