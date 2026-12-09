module Parse where

data Instr
  = At Int Int
  | Offset Int Int String
  | Between String String
  | Twice String String -- Not in input, but derived from `Between` later
  deriving (Eq, Show)

type Input = [(String, Instr)]

parse :: String -> Input
parse = map parseLine . filter (not . null . words) . lines

parseLine :: String -> (String, Instr)
parseLine s = case words s of
  [name, "is", "at", xy] ->
    let (x, y) = splitComma xy in (name, At x y)
  [name, "is", dxy, "from", other] ->
    let (dx, dy) = splitComma dxy in (name, Offset dx dy other)
  [name, "is", "between", a, "and", b] ->
    (name, Between a b)
  _ -> error ("unrecognized: " ++ s)

readPos :: String -> Int
readPos = read . dropWhile (=='+')

splitComma :: String -> (Int, Int)
splitComma s =
  case break (== ',') s of
    (x, ',' : y) -> (readPos x, readPos y)
    _ -> error ("bad coords: " ++ s)
