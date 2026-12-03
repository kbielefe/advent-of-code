module Parse where

import Data.List (elemIndex)
import Data.Maybe (mapMaybe)

type Input = [Int]

parse :: String -> Input
parse = mapMaybe (`elemIndex` "roygbv")
