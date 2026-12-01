module Day11 where

import Common
import Inputs (InputType (..), readInput)

day11SampleInput, day11ActualInput :: IO (Maybe String)
day11SampleInput = readInput Sample 11
day11ActualInput = readInput Actual 11

day11 :: IO ((String, String), (String, String))
day11 = do
  s <- maybe ("", "") solve <$> day11SampleInput
  a <- maybe ("", "") solve <$> day11ActualInput
  return (s, a)

-- >>> day11

solve :: String -> (String, String)
solve = const ("", "")