module Solve where

import Parse
import AoC.Graph (bfs)
import Data.List (find, nub, sort)
import Data.Maybe (fromJust)
import Data.Tuple.Extra (snd3, thd3)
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

distance :: Graph -> Int -> Int -> Int
distance graph from to = fromJust $ fmap fst $ thd3 $ bfs getNeighbors goDeeper goal updateState updatePath () 0 from where
    getNeighbors _ _ = maybe HS.empty (HS.fromList) . flip HM.lookup graph
    goDeeper _ _ _ = True
    goal _ _ n = n == to
    updateState _ _ _ = ()
    updatePath _ p _ = p + 1

distanceToSide :: Graph -> HS.HashSet Int -> Int -> Int
distanceToSide graph side from = fromJust $ fmap fst $ thd3 $ bfs getNeighbors goDeeper goal updateState updatePath () 0 from where
    getNeighbors _ _ = maybe HS.empty (HS.fromList) . flip HM.lookup graph
    goDeeper _ _ _ = True
    goal _ _ n = HS.member n side
    updateState _ _ _ = ()
    updatePath _ p _ = p + 1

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

-- | All lights the given distance from the point
--   Transforms into uv-space so it's easier in manhattan space
lightsDistance :: Int -> Int -> Int -> [(Int, Int)]
lightsDistance x y d = map fromUV square where
  u = x + y
  v = x - y
  fromUV (u, v) = ((u+v) `div` 2, (u-v) `div` 2)
  square =
    (map (u-d,) [v-d..v+d]) ++
    (map (u+d,) [v-d..v+d]) ++
    (map (,v-d) [u-d..u+d]) ++
    (map (,v+d) [u-d..u+d])

part1 :: Input -> Int
part1 input = gridMiddle graph $ middles $ oppositeSides $ sides graph $ corners graph where
  graph = toGraph input

part2 :: Input -> String
part2 input = stringAnswer answer where
  graph = toGraph input
  corners' = corners graph
  refCorner = head corners'
  cornerSides = map HS.fromList $ filter (\side -> head side == refCorner || last side == refCorner) $ sides graph $ corners'
  xDist = abs ((distanceToSide graph (head cornerSides) 1) - (distanceToSide graph (head cornerSides) 2026))
  yDist = abs ((distanceToSide graph (last cornerSides) 1) - (distanceToSide graph (last cornerSides) 2026))
  knownDistance x y id = lightsDistance x y (distance graph 2026 id)
  distances = [knownDistance 47 30 1, knownDistance 29 59 2, knownDistance 56 35 3]
  distanceSets = map HS.fromList distances
  stringAnswer (x, y) = (show x) ++ "," ++ (show y)
  answer = fromJust $ find (\(x, _) -> abs (x - 47) == xDist || abs (x - 47) == yDist) $ HS.toList $ foldr1 HS.intersection distanceSets
