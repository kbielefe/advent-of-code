module Solve where

import Parse
import AoC.BFS (bfs)
import Data.List (find, nub)
import Data.Maybe (fromJust)
import Data.Tuple.Extra (snd3)
import qualified Data.HashMap.Lazy as HM
import qualified Data.HashSet      as HS
import Debug.Trace

type Graph = HM.HashMap Int [Int]

toGraph :: Input -> Graph
toGraph = HM.fromListWith (++) . concatMap expand where
  expand (k, vs) = concatMap (\v -> [(k, [v]), (v, [k])]) vs

corners :: Graph -> [Int]
corners = HM.keys . HM.filter ((==2) . length)

-- | corners to paths between corners
sides :: Graph -> [Int] -> [[Int]]
sides graph corners = concatMap sidesFromCorner corners where
  sidesFromCorner corner = snd3 $ bfs getNeighbors goDeeper goal updateState updatePath [] [corner] corner where
    getNeighbors _ _ = maybe HS.empty (HS.fromList) . flip HM.lookup graph
    goDeeper _ _ _ = True
    goal s _ _ = length s == 2
    updateState s p n = if isOtherCorner n then p : s else s
    updatePath _ p n = n : p
    isOtherCorner n = n /= corner && n `elem` corners

oppositeSides :: [[Int]] -> [[Int]]
oppositeSides sides = [firstSide, oppositeSide] where
  firstSide = head sides
  oppositeSide = fromJust $ find isOpposite sides
  isOpposite side =
    (head firstSide /= head side) &&
    (last firstSide /= head side) &&
    (head firstSide /= last side) &&
    (last firstSide /= last side)

middles :: [[Int]] -> [Int]
middles = nub . map middle where
  middle path = head $ drop ((length path) `div` 2) path

gridMiddle :: Graph -> [Int] -> Int
gridMiddle graph edgeMiddles = fromJust $ find (flip notElem edgeMiddles) $ middles $ sides graph edgeMiddles

part1 :: Input -> Int
part1 input = gridMiddle graph $ middles $ oppositeSides $ sides graph $ corners graph where
  graph = toGraph input

part2 :: Input -> String
part2 _ = ""
