module Parse where

data Color = Red | Orange | Yellow | Green | Blue | Violet
  deriving (Eq, Show)

type Input = [Color]

parse :: String -> Input
parse = map toColor . filter (`elem` "roygbv")
  where
    toColor 'r' = Red
    toColor 'o' = Orange
    toColor 'y' = Yellow
    toColor 'g' = Green
    toColor 'b' = Blue
    toColor 'v' = Violet
    toColor _ = error "invalid color"
