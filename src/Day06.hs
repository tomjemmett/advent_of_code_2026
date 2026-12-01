module Day06 where

import Common
import Data.Bifunctor (bimap)
import Inputs (InputType (..), readInput)
import Text.Parsec qualified as P

day06SampleInput, day06ActualInput :: IO (Maybe String)
day06SampleInput = readInput Sample 6
day06ActualInput = readInput Actual 6

day06 :: IO ((String, String), (String, String))
day06 = do
  s <- maybe ("", "") solve <$> day06SampleInput
  a <- maybe ("", "") solve <$> day06ActualInput
  return (s, a)

-- >>> day06

solve :: String -> (String, String)
solve = const ("", "")