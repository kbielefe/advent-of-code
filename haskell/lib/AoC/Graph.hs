module AoC.Graph where

import Data.Hashable (Hashable)
import Data.Sequence (Seq (..), (><))
import Data.Tuple.Extra (fst3)
import qualified Data.Foldable as F
import qualified Data.HashSet  as HS
import qualified Data.Sequence as Seq

-- | Breadth-first search for general-purpose use
--  
--   Returns 
--     - all visited nodes (including initial and goal)
--     - the global state
--     - path data and node if the goal was reached.
bfs :: Hashable n =>
  (s -> p -> n -> HS.HashSet n) -- ^ return a node's neighbors
  -> (s -> p -> n -> Bool)      -- ^ whether to go deeper in the graph
  -> (s -> p -> n -> Bool)      -- ^ whether the goal has been reached. Take care to exclude the initial node.
  -> (s -> p -> n -> s)         -- ^ update the global state (such as cache or multiple goals)
  -> (s -> p -> n -> p)         -- ^ update the path data from the parent's path data and the current node
  -> s                          -- ^ initial global state
  -> p                          -- ^ initial path data (such as distance or nodes along the path)
  -> n                          -- ^ the initial node
  -> (HS.HashSet n, s, Maybe (p, n)) 
bfs getNeighbors goDeeper goal updateState updatePath initialState initialPath initialNode =
  helper initialState HS.empty (Seq.singleton (initialPath, initialNode)) where
    helper state visited queue = case queue of
      rest :|> (path, node) | goal state path node -> (HS.insert node visited, state, Just (path, node))
      rest :|> (path, node) -> helper newState newVisited newQueue where
        newState = updateState state path node
        newVisited = HS.insert node visited
        addPath node = (updatePath state path node, node)
        alreadyQueued = HS.fromList $ F.toList $ fmap snd queue
        newNeighborsQueue = fmap addPath $ Seq.fromList $ HS.toList newNeighbors
        newNeighbors = flip HS.difference alreadyQueued $ HS.difference (getNeighbors state path node) newVisited
        newQueue = if goDeeper state path node then newNeighborsQueue >< rest else rest
      otherwise -> (visited, state, Nothing)

toposort :: Hashable n =>
  (g -> HS.HashSet n)         -- ^ All graph nodes with in-degree zero
  -> (g -> HS.HashSet n -> g) -- ^ Remove nodes from the graph (and update in-degree)
  -> g                        -- ^ The initial graph
  -> [n]                      -- ^ Nodes in (one undefined) topological order.
toposort inDegreeZero removeNodes = helper HS.empty where
    helper visited graph = case HS.toList nodes of
        [] -> []
        list -> list ++ helper (HS.union visited nodes) (removeNodes graph nodes)
      where
        nodes = HS.difference (inDegreeZero graph) visited

reachable :: Hashable n =>
    (n -> HS.HashSet n) -- ^ return a node's neighbors
    -> n                -- ^ initial node
    -> HS.HashSet n     -- ^ all nodes reachable from the initial node (including the initial node)
reachable getNeighbors = fst3 . bfs neighbors goDeeper goal updateState updatePath () () where
    neighbors _ _ n = getNeighbors n
    goDeeper _ _ _ = True
    goal _ _ _ = False
    updateState _ _ _ = ()
    updatePath _ _ _ = ()
