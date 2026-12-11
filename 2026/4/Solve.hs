module Solve where

import Parse
import Data.List (find, nub)
import Data.Maybe (catMaybes, fromJust)
import Data.HashMap.Lazy (empty, (!?), insert)

fitsInSize :: Barcode -> Int -> Bool
fitsInSize barcode size = fits empty 0 barcode where
  next idx = (idx + 1) `mod` size 
  fits instructions _ [] = True
  fits instructions idx (Nothing : barcode) = fits instructions (next idx) barcode
  fits instructions idx (Just color : barcode) = case (instructions !? idx) of
    Nothing             -> fits (insert idx color instructions) (next idx) barcode
    Just c | c == color -> fits instructions (next idx) barcode
    otherwise           -> False

minInstructions :: Barcode -> Int
minInstructions barcode = fromJust $ find (fitsInSize barcode) [minSize..maxSize] where
  minSize = max 1 $ length $ nub $ catMaybes barcode
  maxSize = length barcode

part1 :: Input -> Int
part1 = sum . map minInstructions

part2 :: Input -> Int
part2 = minInstructions . concat
