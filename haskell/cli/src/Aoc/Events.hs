module Aoc.Events
  ( CalendarDay (..)
  , eventDays
  , isEventDay
  ) where

-- Event length is data. 2025 and 2026 have 12 days. A year that is not listed is not a puzzle year.
eventDays :: [(Int, Int)]
eventDays =
  [ (2015, 25)
  , (2016, 25)
  , (2017, 25)
  , (2018, 25)
  , (2019, 25)
  , (2020, 25)
  , (2021, 25)
  , (2022, 25)
  , (2023, 25)
  , (2024, 25)
  , (2025, 12)
  , (2026, 12)
  ]

data CalendarDay = CalendarDay { calYear :: Int, calDay :: Int }
  deriving (Eq, Show)

isEventDay :: Int -> Int -> Bool
isEventDay year day =
  case lookup year eventDays of
    Nothing -> False
    Just days -> day >= 1 && day <= days
