module Parse where

data Dir = L | R deriving (Eq, Show)

data Rotation = Rotation Dir Int deriving (Eq, Show)

data Click = Click Dir deriving (Eq, Show)

type Input = [Rotation]

parse :: String -> Input
parse = map parseRotation . filter (not . null) . lines . filter (/= '\r')

parseRotation :: String -> Rotation
parseRotation ('L' : n) = Rotation L (read n)
parseRotation ('R' : n) = Rotation R (read n)
parseRotation _ = error "bad rotation"
