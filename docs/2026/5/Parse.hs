module Parse where
import Data.Maybe (fromJust, listToMaybe)

data Button
  = Append Int
  | Mul Int
  | Div Int
  | Replace Char Char
  | Oct
  | Bksp
  deriving (Eq, Show)

type Input = [Button]

parse :: String -> Input
parse = map button . words
  where
    button s =
      case strip s of
        "oct" -> Oct
        "bksp" -> Bksp
        '*' : n -> Mul (read n)
        '/' : n -> Div (read n)
        body ->
          case span (/= '-') body of
            (a, '-' : '>' : b) -> Replace (fromJust (listToMaybe a)) (fromJust (listToMaybe b))
            _ -> Append (read body)
    strip ('[' : xs) = takeWhile (/= ']') xs
    strip xs = xs
