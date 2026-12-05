module Solve where

import Parse
import Numeric (showOct)
import Data.IntSet (IntSet, empty, insert, member, elems)
import Control.Monad (void, unless)
import Control.Monad.Extra (unlessM)
import Control.Monad.State.Lazy (State, execState, gets, modify)
import Debug.Trace

type Cache = State IntSet ()
type Display = Int
type Depth = Int

press :: Display -> Button -> Display
press 0 (Append x) = x
press d (Append x) = d*10+x
press d (Mul x) = d*x
press d (Div x) = d `div` x
press d (Replace x y) = read $ map (\c -> if x == c then y else c) $ show d
press d Oct = read $ showOct d []
press 0 Bksp = 0
press d Bksp = d `div` 10

possibleDisplays :: Display -> Depth -> [Button] -> Cache
possibleDisplays display depth buttons = putCache >> pressButtons where
  clamp result = if result > 9999 then display else result
  checkCache d = unlessM $ gets $ member d
  putCache = modify $ insert display
  checkDepth = unless (depth == 0)
  pressButtons = void $ traverse pressButton buttons
  pressButton button = do
    let newDisplay = clamp $ press display button
    checkDepth $ checkCache newDisplay $ possibleDisplays newDisplay (depth - 1) buttons


answer :: Depth -> [Button] -> Int
answer depth buttons = sum $ traceShowId $ elems $ execState (possibleDisplays 0 depth buttons) empty

part1 :: [Button] -> Int
part1 = answer 3

part2 :: [Button] -> Int
part2 = answer (-1)
