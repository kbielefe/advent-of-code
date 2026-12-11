module Solve where

import Parse

answer :: Input -> Int
answer = length . filter (0 ==) . scanl rotate startPosition

part2 :: Input -> Int
part2 = answer . (expand =<<)

rotate :: Int -> Rotation -> Int
rotate start (Rotation L count) = (start - count) `mod` 100
rotate start (Rotation R count) = (start + count) `mod` 100

expand :: Rotation -> [Rotation]
expand (Rotation dir count) = replicate count (Rotation dir 1)

startPosition :: Int
startPosition = 50

data Step = Step
  { position :: Int
  , hitZero :: Bool
  , rotationDone :: Bool
  } deriving (Eq, Show)

steps :: Input -> [Step]
steps _ = []

afterClick :: Int -> Click -> Int
afterClick _ _ = 0

clicksAtZero :: Int -> Rotation -> Int
clicksAtZero _ _ = 0

landed :: Int -> Rotation -> Int
landed _ _ = 0

-- Clicks in one rotation that point at 0 before that rotation finishes.

zerosDuring :: Int -> Rotation -> Int
zerosDuring _ _ = 0
