module Day08 where

import Common
import Data.Word (Word8)
import Inputs (InputType (..), readInput)
import Text.Parsec qualified as P

type Password = (String, Int, Int)

day08SampleInput, day08ActualInput :: IO (Maybe String)
day08SampleInput = readInput Sample 8
day08ActualInput = readInput Actual 8

day08 :: IO ((String, String), (String, String))
day08 = do
  s <- maybe ("", "") solve <$> day08SampleInput
  a <- maybe ("", "") solve <$> day08ActualInput
  return (s, a)

-- >>> day08
-- (("dceacbed","edebcaac"),("gvhjrvqpmrhjqpmg","qvrmgjqpmgvhjqpr"))

solve :: String -> (String, String)
solve (parseInput -> input) = (part1 input, part2 input)

parseInput :: String -> Password
parseInput = parse do
  seed <- P.string "Seed: " *> P.many1 P.alphaNum
  P.endOfLine
  start <- P.string "Password start: " *> number
  length <- P.string "Password length: " *> number
  return (seed, start, length)

part1 :: Password -> String
part1 = getPassword 0

part2 :: Password -> String
part2 = getPassword 100000000000000

getPassword :: Int -> Password -> String
getPassword offset (seed, start, len) =
  map (f . (offset + start - 1 +)) [0 .. len - 1]
  where
    s = length seed
    f i =
      if i < s
        then seed !! i
        else f q
      where
        n = i - s + 1
        p = invTriangular n
        o = (p * (p + 1)) `div` 2 - n
        q = p + o - 1

invTriangular :: Int -> Int
invTriangular t = ceiling $ (-1 + sqrt (1 + 8 * tf)) / 2
  where
    tf = fromIntegral t
