module Parse where

data Input = Input
  { seed :: String
  , passwordStart :: Int
  , passwordLength :: Int
  }
  deriving (Eq, Show)

parse :: String -> Input
parse text = case map words (filter (not . null) (lines text)) of
  [ ["Seed:", seedValue]
    , ["Password", "start:", start]
    , ["Password", "length:", len]
    ] -> Input seedValue (read start) (read len)
  _ -> error "unrecognized input"
