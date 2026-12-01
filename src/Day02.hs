module Day02 where

import Common
import Inputs (InputType (..), readInput)

day02SampleInput, day02ActualInput :: IO (Maybe String)
day02SampleInput = readInput Sample 2
day02ActualInput = readInput Actual 2

day02 :: IO ((String, String), (String, String))
day02 = do
  s <- maybe ("", "") solve <$> day02SampleInput
  a <- maybe ("", "") solve <$> day02ActualInput
  return (s, a)

-- >>> day02

solve :: String -> (String, String)
solve = const ("", "")