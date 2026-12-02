module Day02 where

import Common
import Data.Function (on)
import Data.HashMap.Strict qualified as M
import Data.List (elemIndex, maximumBy)
import Data.Maybe (fromMaybe)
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
-- (("16","25"),("3362","5509"))

distance :: Char -> Char -> Int
distance from to = if from == to then 6 else (idx to - idx from) `mod` 6
  where
    idx c = fromMaybe 0 $ elemIndex c "roygbv"

solve :: String -> (String, String)
solve input = (show $ part1 input, show $ part2 input)

part1 :: String -> Int
part1 = snd . foldl' f ('r', 0) . head . lines
  where
    f :: (Char, Int) -> Char -> (Char, Int)
    f (p, a) i = (i, a + distance p i)

-- >>> part2 "rybryb" == 32
-- True
part2 :: String -> Int
part2 input = go ('r', 0) m
  where
    m = M.fromListWith (+) $ map (,1) $ head $ lines input
    go (p, a) m = if M.null m then a else go (p', a + distance p p') m'
      where
        p' = maximumBy (compare `on` distance p) $ M.keys m
        m' = M.update (\c -> if c == 1 then Nothing else Just (c - 1)) p' m
