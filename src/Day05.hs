module Day05 where

import Common
import Data.HashSet qualified as S
import Inputs (InputType (..), readInput)
import Numeric (showOct)
import Text.Parsec qualified as P
import Text.Parsec.String (Parser)

data Operation
  = Append Int
  | Multiply Int
  | Divide Int
  | Replace Int Int
  | Oct
  | Bksp
  deriving (Show, Eq)

day05SampleInput, day05ActualInput :: IO (Maybe String)
day05SampleInput = readInput Sample 5
day05ActualInput = readInput Actual 5

day05 :: IO ((String, String), (String, String))
day05 = do
  s <- maybe ("", "") solve <$> day05SampleInput
  a <- maybe ("", "") solve <$> day05ActualInput
  return (s, a)

-- >>> day05
-- (("4268","35332647"),("24972","38828852"))

solve :: String -> (String, String)
solve (parseInput -> input) = (show $ part1 input, show $ part2 input)

part1 :: [Operation] -> Int
part1 input = sum $ go 3 $ S.singleton 0
  where
    go 0 s = s
    go n s = go (pred n) s'
      where
        s' = S.fromList do
          op <- input
          j <- S.toList s
          pure $ apply op j

part2 :: [Operation] -> Int
part2 input = go (S.singleton 0, S.empty)
  where
    go (frontier, visited) =
      if S.null frontier
        then sum (S.toList visited)
        else go $ foldl' process (S.empty, visited) (S.toList frontier)

    process nv x = foldl' (step x) nv input

    step x (next, visited) op =
      if y > 9999 || S.member y visited
        then (next, visited)
        else
          (S.insert y next, S.insert y visited)
      where
        y = apply op x

apply :: Operation -> Int -> Int
apply = \case
  (Append n) -> (+ n) . (* 10)
  (Multiply n) -> (* n)
  (Divide n) -> (`div` n)
  (Replace a b) -> replace a b
  Oct -> read . (`showOct` "")
  Bksp -> (`div` 10)

replace :: Int -> Int -> Int -> Int
replace from to = go 1
  where
    go place n
      | n < 10 = digit n * place
      | otherwise =
          digit (n `mod` 10) * place
            + go (place * 10) (n `div` 10)

    digit n = if n == from then to else n

parseInput :: String -> [Operation]
parseInput = parse (p `P.sepEndBy` P.space)
  where
    p = P.between (P.char '[') (P.char ']') $ P.choice $ map P.try pOp
    pOp = [pMultiply, pDivide, pReplace, pOct, pBksp, pAppend]
    pAppend = Append <$> number
    pMultiply = Multiply <$> (P.char '*' *> number)
    pDivide = Divide <$> (P.char '/' *> number)
    pReplace = Replace <$> (number <* P.string "->") <*> number
    pOct = Oct <$ P.string "oct"
    pBksp = Bksp <$ P.string "bksp"
