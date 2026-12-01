module Day08 where

import Common
import Inputs (InputType (..), readInput)

day08SampleInput, day08ActualInput :: IO (Maybe String)
day08SampleInput = readInput Sample 8
day08ActualInput = readInput Actual 8

day08 :: IO ((String, String), (String, String))
day08 = do
  s <- maybe ("", "") solve <$> day08SampleInput
  a <- maybe ("", "") solve <$> day08ActualInput
  return (s, a)

-- >>> day08

solve :: String -> (String, String)
solve = const ("", "")