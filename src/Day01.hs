module Day01 where

import Common
import Data.Function (on)
import Data.IntMap qualified as M
import Data.List (sortBy)
import Inputs (InputType (..), readInput)

day01SampleInput, day01ActualInput :: IO (Maybe String)
day01SampleInput = readInput Sample 1
day01ActualInput = readInput Actual 1

day01 :: IO ((String, String), (String, String))
day01 = do
  s <- maybe ("", "") solve <$> day01SampleInput
  a <- maybe ("", "") solve <$> day01ActualInput
  return (s, a)

-- >>> day01
-- (("193050","186276"),("104035328","485695285"))

solve :: String -> (String, String)
solve input = (p1, p2)
  where
    i = parseInput input
    f = show . product . take 3
    p1 = f $ reverse i
    p2 = f i

parseInput :: String -> [Int]
parseInput =
  map fst
    . sortBy (flip compare `on` snd)
    . M.toList
    . M.fromListWith (+)
    . map ((,1) . read)
    . lines
