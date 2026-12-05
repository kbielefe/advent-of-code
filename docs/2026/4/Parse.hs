module Parse where

type Color = Char
type Barcode = [Maybe Color]
type Input = [Barcode]

parse :: String -> Input
parse = map (map cell) . filter (not . null) . lines
  where
    cell '?' = Nothing
    cell c = Just c
