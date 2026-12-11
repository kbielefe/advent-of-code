module Parse where

import Data.Set (Set)
import qualified Data.Set as Set

type Input = Set (Int, Int)

parse :: String -> Input
parse raw =
  let rows = filter (not . null) (lines raw)
      trees =
        Set.fromList
          [ (x, y)
          | (y, row) <- zip [0 ..] rows
          , (x, ch) <- zip [0 ..] row
          , ch == '#'
          ]
   in trees
