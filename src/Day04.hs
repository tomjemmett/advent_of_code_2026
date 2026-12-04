module Day04 where

import Common
import Data.List (transpose)
import Data.List.Split (chunksOf)
import Inputs (InputType (..), readInput)

day04SampleInput, day04ActualInput :: IO (Maybe String)
day04SampleInput = readInput Sample 4
day04ActualInput = readInput Actual 4

day04 :: IO ((String, String), (String, String))
day04 = do
  s <- maybe ("", "") solve <$> day04SampleInput
  a <- maybe ("", "") solve <$> day04ActualInput
  return (s, a)

-- >>> day04
-- (("16","29"),("7968","1978"))

solve :: String -> (String, String)
solve input = (show p1, show p2)
  where
    i = lines input
    p1 = sum $ map instructions i
    p2 = instructions $ concat i

instructions :: String -> Int
instructions barcode = go 1
  where
    go i = if all isValid t then i else go $ succ i
      where
        t = transpose $ chunksOf i barcode
    isValid [_] = True
    isValid (x : y : xs)
      | y == '?' = isValid (x : xs)
      | x == '?' = isValid (y : xs)
      | x == y = isValid (y : xs)
      | otherwise = False
