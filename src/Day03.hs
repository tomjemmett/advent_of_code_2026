module Day03 where

import Common
import Data.HashSet qualified as S
import Inputs (InputType (..), readInput)

day03SampleInput, day03ActualInput :: IO (Maybe String)
day03SampleInput = readInput Sample 3
day03ActualInput = readInput Actual 3

day03 :: IO ((String, String), (String, String))
day03 = do
  s <- maybe ("", "") solve <$> day03SampleInput
  a <- maybe ("", "") solve <$> day03ActualInput
  return (s, a)

-- >>> day03
-- (("5","6"),("331","1369"))

solve :: String -> (String, String)
solve (parseInput -> input) = (show p1, show $ p1 + p2)
  where
    p1 = countSquares (\_ _ -> [0]) input
    p2 = countSquares (\i c -> [1 .. min i c]) input

parseInput :: String -> [Point2d]
parseInput input =
  [ (r, c)
  | (r, row) <- zip [0 ..] $ lines input,
    (c, v) <- zip [0 ..] row,
    v == '#'
  ]

countSquares :: (Int -> Int -> [Int]) -> [Point2d] -> Int
countSquares fn input = sum $ map findSquares input
  where
    maxRow = maximum $ map fst input
    hs = S.fromList input

    findSquares (r, c) =
      sum
        [ 1
        | i <- [1 .. maxRow - r],
          j <- fn (i - 1) c,
          isSquare (r, c) i j
        ]

    isSquare (r, c) i j =
      S.member (r + i - j, c - j) hs
        && S.member (r + j, c + i - j) hs
        && S.member (r + i, c + i - 2 * j) hs
