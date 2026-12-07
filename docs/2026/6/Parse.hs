module Parse where

type Input = [(Int, [Int])]

parse :: String -> Input
parse = map parseLine . filter (not . null) . lines . filter (/= '\r')

parseLine :: String -> (Int, [Int])
parseLine line =
  case break (== '-') line of
    (ident, '-' : rest) -> (read ident, map read (splitComma rest))
    _ -> error ("bad line: " ++ line)

splitComma :: String -> [String]
splitComma "" = []
splitComma s =
  let (h, t) = break (== ',') s
  in h : case t of
    ',' : rest -> splitComma rest
    _ -> []
