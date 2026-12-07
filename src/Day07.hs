module Day07 where

import Common
import Control.Monad (forM, forM_)
import Data.List (nub)
import Data.Map.Strict qualified as M
import Data.Ratio (numerator)
import Data.SBV hiding (solve)
import Data.SBV.Control
import Inputs (InputType (..), readInput)
import Text.Parsec qualified as P

data Instruction
  = IsAt String Point2d
  | IsFrom String String Point2d
  | IsBetween String String String
  deriving (Show)

day07SampleInput, day07ActualInput :: IO (Maybe String)
day07SampleInput = readInput Sample 7
day07ActualInput = readInput Actual 7

day07 :: IO ((String, String), (String, String))
day07 = do
  s <- day07SampleInput >>= maybe (pure ("", "")) solve
  a <- day07ActualInput >>= maybe (pure ("", "")) solve
  pure (s, a)

-- >>> day07
-- (("10185,13797",""),("15286,14726","11719,14667"))

solve :: String -> IO (String, String)
solve input = do
  let instructions = parseInput input
  p1 <- solveFor "SHOVEL" instructions
  p2 <- solveFor "X" instructions
  pure (p1, p2)

solveFor :: String -> [Instruction] -> IO String
solveFor target ins = do
  if target `elem` locationNames ins
    then do
      result <- find ins target
      pure $ maybe "" getAnswer result
    else pure ""

getAnswer :: (AlgReal, AlgReal) -> String
getAnswer (x, y) = f x ++ "," ++ f y
  where
    f n = show $ numerator $ toRational n

real :: Int -> SReal
real = literal . fromIntegral

find ::
  [Instruction] ->
  String ->
  IO (Maybe (AlgReal, AlgReal))
find ins target = runSMTWith z3 $ do
  -- Create symbolic real coordinates for every location.
  points <- forM (locationNames ins) $ \name -> do
    x <- sReal (name ++ "_x")
    y <- sReal (name ++ "_y")
    pure (name, (x, y))

  let locations = M.fromList points

  -- Apply all instructions as constraints.
  forM_ ins $ \case
    IsAt name (x, y) -> do
      let (px, py) = locations M.! name
      constrain (px .== real x)
      constrain (py .== real y)
    IsFrom name other (dx, dy) -> do
      let (px, py) = locations M.! name
          (ox, oy) = locations M.! other
      constrain (px .== ox + real dx)
      constrain (py .== oy + real dy)
    IsBetween name b c -> do
      let (px, py) = locations M.! name
          (bx, by) = locations M.! b
          (cx, cy) = locations M.! c
      constrain (2 * px .== bx + cx)
      constrain (2 * py .== by + cy)

  -- Solve and retrieve the requested location.
  query $ do
    result <- checkSat

    case result of
      Sat -> do
        let (x, y) = locations M.! target
        vx <- getValue x
        vy <- getValue y
        pure $ Just (vx, vy)

locationNames :: [Instruction] -> [String]
locationNames = nub . concatMap names
  where
    names (IsAt a _) = [a]
    names (IsFrom a b _) = [a, b]
    names (IsBetween a b c) = [a, b, c]

parseInput :: String -> [Instruction]
parseInput = parse (p `P.sepEndBy` P.newline)
  where
    p = P.choice $ P.try <$> [pAt, pFrom, pBetween]

    pAt = IsAt <$> (P.many1 P.upper <* P.string " is at ") <*> pPoint

    pFrom = do
      i <- P.many1 P.upper <* P.string " is "
      xy <- pPoint
      j <- P.string " from " *> P.many1 P.upper
      pure $ IsFrom i j xy

    pBetween = do
      i <- P.many1 P.upper <* P.string " is between "
      j <- P.many1 P.upper <* P.string " and "
      k <- P.many1 P.upper
      pure $ IsBetween i j k

    pPoint = (,) <$> number' <*> (P.char ',' *> number')
