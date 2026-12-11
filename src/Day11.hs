module Day11 where

import Common
import Control.Monad (when)
import Control.Monad.State.Strict
import Data.Functor (($>))
import Data.List (sortOn)
import Inputs (InputType (..), readInput)
import Text.Parsec qualified as P

day11SampleInput, day11ActualInput :: IO (Maybe String)
day11SampleInput = readInput Sample 11
day11ActualInput = readInput Actual 11

day11 :: IO ((String, String), (String, String))
day11 = do
  s <- maybe ("", "") solve <$> day11SampleInput
  a <- maybe ("", "") solve <$> day11ActualInput
  return (s, a)

-- >>> day11
-- (("3545","40"),("146879098","142334843696220"))

solve :: String -> (String, String)
solve input = (show p1, show p2)
  where
    p1 = part1 input
    p2 = part2 input

part1 :: String -> Int
part1 input =
  case runState (P.runParserT p () "" input) 2026 of
    (Left err, _) -> error (show err)
    (Right _, acc) -> acc
  where
    p = (`P.sepEndBy` P.endOfLine) do
      P.string "acc = "
      x <- pVal
      op <- pOp
      y <- pVal

      cond <- P.try pIf P.<|> pure True

      acc <- lift get
      when cond $ lift $ put (op (x acc) (y acc))

    pVal = P.try (P.string "acc" $> id) P.<|> (const <$> pNumber)

    pOp = P.space *> (P.try pAdd P.<|> pSub) <* P.space
      where
        pAdd = P.char '+' $> (+)
        pSub = P.char '-' $> (-)

    pComp = P.space *> (P.try pLt P.<|> pGt) <* P.space
      where
        pLt = P.char '<' $> (<)
        pGt = P.char '>' $> (>)

    pNumber =
      P.choice
        [ P.char '-' *> fmap negate digits,
          P.char '+' *> digits,
          digits
        ]
      where
        digits = read <$> P.many1 P.digit

    pIf = do
      P.string " if acc"
      comp <- pComp
      y <- pNumber
      acc <- lift get
      pure (comp acc y)

part2 :: String -> Int
part2 input =
  case runState (P.runParserT p () "" revInput) [(2026, 2026)] of
    (Left err, _) -> error (show err)
    (Right _, acc) -> sum $ map (\(a, b) -> b - a + 1) acc
  where
    revInput = unlines $ reverse $ lines input
    p = (`P.sepEndBy` P.endOfLine) do
      v <- P.try pAccX P.<|> pXAcc

      cond <- P.try pIf P.<|> pure (const True)

      lift $ modify $ reverseIntervals v cond

    pAccX = P.string "acc = acc" *> pInvOp <*> pNumber

    pXAcc = do
      x <- P.string "acc = " *> pNumber
      op <- pOp <* P.string "acc"
      pure (op x)

    pOp = P.space *> (P.try pAdd P.<|> pSub) <* P.space
      where
        pAdd = P.char '+' $> (+)
        pSub = P.char '-' $> (-)

    pInvOp = P.space *> (P.try pAdd P.<|> pSub) <* P.space
      where
        pAdd = P.char '+' $> flip (-)
        pSub = P.char '-' $> (+)

    pNumber =
      P.choice
        [ P.char '-' *> fmap negate digits,
          P.char '+' *> digits,
          digits
        ]
      where
        digits = read <$> P.many1 P.digit

    pComp = do
      op <- P.space *> (pLt P.<|> pGt) <* P.space
      n <- pNumber
      pure (`op` n)
      where
        pLt = P.char '<' $> (<)
        pGt = P.char '>' $> (>)

    pIf = P.string " if acc" *> pComp

    reverseIntervals :: (Int -> Int) -> (Int -> Bool) -> [Interval] -> [Interval]
    reverseIntervals inv cond = reduceIntervals . concatMap reverseOne
      where
        reverseOne interval =
          restrict cond True (mapInterval inv interval)
            ++ restrict cond False interval

    mapInterval :: (Int -> Int) -> Interval -> Interval
    mapInterval f (lo, hi) = (min a b, max a b)
      where
        a = f lo
        b = f hi

    restrict :: (Int -> Bool) -> Bool -> Interval -> [Interval]
    restrict cond expected interval@(lo, hi)
      | cond lo == cond hi = [interval | cond lo == expected]
      | cond lo == expected = [(lo, boundary - 1)]
      | otherwise = [(boundary, hi)]
      where
        boundary = search lo hi

        search l h
          | l == h = l
          | cond mid == cond lo = search (mid + 1) h
          | otherwise = search l mid
          where
            mid = fromInteger ((toInteger l + toInteger h) `div` 2)

    reduceIntervals :: [Interval] -> [Interval]
    reduceIntervals = reverse . foldl' merge [] . sortOn fst
      where
        merge [] x = [x]
        merge ((a, b) : xs) (c, d)
          | c <= b + 1 = (a, max b d) : xs
          | otherwise = (c, d) : (a, b) : xs
