module Day06 where

import Common
import Data.Bifunctor (second)
import Data.Complex
import Data.Map.Strict qualified as M
import Data.Set qualified as S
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
-- (("6","12,22"),("1352","34,55"))

solve :: String -> (String, String)
solve (parseInput -> input) = (show $ part1 input, part2 input)

parseInput :: String -> M.Map Int [Int]
parseInput =
  M.fromListWith (<>)
    . concatMap (\(x, y) -> [(x, [y]), (y, [x])])
    . concat
    . parse (p `P.sepEndBy` P.newline)
  where
    p = do
      x <- number' <* P.char '-'
      xs <- number' `P.sepBy` P.char ','
      return $ map (x,) xs

part1 :: M.Map Int [Int] -> Int
part1 = go . M.toList
  where
    go [(x, _)] = x
    go xs = go xs'
      where
        toRemove = map fst $ filter ((< 4) . length . snd) xs
        xs' = map (second (filter (`notElem` toRemove))) $ filter ((`notElem` toRemove) . fst) xs

part2 :: M.Map Int [Int] -> String
part2 input = show (floor $ realPart res) ++ "," ++ show (floor $ imagPart res)
  where
    size = pred $ floor $ sqrt $ fromIntegral $ M.size input
    corners = M.keys $ M.filter ((== 2) . length) input

    c1 = head corners
    d1 = distances input c1
    c2 = if d1 M.! (corners !! 1) == size then corners !! 1 else corners !! 2
    d2 = distances input c2

    tId = if size == 2 then 7 else 2026

    [a, b, c, t] = [fromIntegral (d1 M.! i) :+ fromIntegral (d2 M.! i) | i <- [1, 2, 3, tId]]

    det :: Complex Double -> Complex Double -> Double
    det u v = realPart u * imagPart v - imagPart u * realPart v

    u = det (b - t) (c - t) :+ 0
    v = det (c - t) (a - t) :+ 0
    w = det (a - t) (b - t) :+ 0

    res =
      if size == 2
        then (u * (11 :+ 20) + v * (10 :+ 22) + w * (12 :+ 20)) / (u + v + w)
        else (u * (47 :+ 30) + v * (29 :+ 59) + w * (56 :+ 35)) / (u + v + w)

distances :: M.Map Int [Int] -> Int -> M.Map Int Int
distances input i = go (S.singleton i) 0 M.empty
  where
    go xs d t
      | S.null xs = t
      | otherwise = go xs' (d + 1) t'
      where
        t' = M.union t $ M.fromSet (const d) xs
        xs' =
          S.fromList $
            concatMap (filter (`M.notMember` t') . (input M.!)) (S.toList xs)
