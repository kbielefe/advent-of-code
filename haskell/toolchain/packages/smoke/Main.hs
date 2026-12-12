module Main where

import qualified Data.HashMap.Strict as HM
import Data.Hashable (hash)
import Data.List.Extra (chunksOf)
import Data.List.Split (splitOn)
import qualified Data.Map as M
import qualified Data.Vector as V
import Data.Void (Void)
import Math.LinearEquationSolver (Solver (Z3), solveIntegerLinearEqs)
import Math.NumberTheory.Roots (integerSquareRoot)
import Text.Megaparsec (Parsec, parseMaybe)
import Text.Megaparsec.Char (string)

-- Compiled inside the image build. Confirms the extra libraries link, and
-- that a boot library such as containers is still visible beside them.
main :: IO ()
main = do
  print (integerSquareRoot (10 :: Int))
  print (V.fromList [1, 2, 3 :: Int] V.! 1)
  print (hash ("aoc" :: String))
  print (HM.lookup "a" (HM.fromList [("a", 1 :: Int)]))
  print (M.lookup 1 (M.fromList [(1, "ok" :: String)]))
  print (parseMaybe (string "hi" :: Parsec Void String String) "hi")
  print (splitOn "," "a,b")
  -- Documented example from Math.LinearEquationSolver. Needs the z3 executable.
  solveIntegerLinearEqs Z3 [[2, 3, 4], [6, -3, 9], [2, 0, 1]] [20, -6, 8] >>= print
  print (chunksOf 2 "abcd")
