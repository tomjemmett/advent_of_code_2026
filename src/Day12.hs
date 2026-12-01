module Day12 where

import Common
import Inputs (InputType (..), readInput)

day12SampleInput, day12ActualInput :: IO (Maybe String)
day12SampleInput = readInput Sample 12
day12ActualInput = readInput Actual 12

day12 :: IO ((String, String), (String, String))
day12 = do
  s <- maybe ("", "") solve <$> day12SampleInput
  a <- maybe ("", "") solve <$> day12ActualInput
  return (s, a)

-- >>> day12

solve :: String -> (String, String)
solve = const ("", "")