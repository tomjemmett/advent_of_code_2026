{-# LANGUAGE TemplateHaskell #-}

module Day10 where

import Algorithm.Search
import Common
import Control.Lens
import Data.List (sort)
import Data.List.Split (splitOn)
import Data.Maybe (catMaybes)
import Data.Vector.Unboxed qualified as V
import Inputs (InputType (..), readInput)

data Grid = Grid
  { width :: Int,
    height :: Int,
    cells :: V.Vector Char
  }
  deriving (Eq)

instance Show Grid where
  show (Grid w h cs) =
    unlines
      [ [cs V.! (y * w + x) | x <- [0 .. w - 1]]
      | y <- [0 .. h - 1]
      ]

fromRows :: [String] -> Grid
fromRows rows =
  Grid
    { width = length (head rows),
      height = length rows,
      cells = V.fromList (concat rows)
    }

(!) :: Grid -> (Int, Int) -> Char
grid ! (x, y) = cells grid V.! (y * width grid + x)

inBounds :: Grid -> Point2d -> Bool
inBounds (Grid w h _) (x, y) = x >= 0 && x < w && y >= 0 && y < h

findIndices :: Char -> Grid -> [(Int, Int)]
findIndices c (Grid w _ cs) =
  [ (i `mod` w, i `div` w)
  | i <- V.toList (V.elemIndices c cs)
  ]

data Region = Region
  { _grid :: Grid,
    _robots :: [Point2d],
    _shelters :: [Point2d]
  }

instance Show Region where
  show (Region grid robots shelters) =
    "Robots: "
      ++ show robots
      ++ "\n"
      ++ "Shelters: "
      ++ show shelters
      ++ "\n"
      ++ "Grid: \n"
      ++ show grid

makeLenses ''Region

day10SampleInput, day10ActualInput :: IO (Maybe String)
day10SampleInput = readInput Sample 10
day10ActualInput = readInput Actual 10

day10 :: IO ((String, String), (String, String))
day10 = do
  s <- maybe ("", "") solve <$> day10SampleInput
  a <- maybe ("", "") solve <$> day10ActualInput
  return (s, a)

-- >>> day10
-- Prelude.undefined

solve :: String -> (String, String)
solve (parseInput -> regions) = (part1 regions, part2 regions)

parseInput :: String -> [Region]
parseInput = map parseGrid . splitOn "\n\n"

parseGrid :: String -> Region
parseGrid input = Region grid robots shelters
  where
    grid = fromRows (lines input)
    robots = sort $ findIndices '@' grid
    shelters = sort $ findIndices 'S' grid

part1 :: [Region] -> String
part1 = show . product . map (sum . findShortestPathForAllRobots)
  where
    findShortestPathForAllRobots :: Region -> [Int]
    findShortestPathForAllRobots region = map (findShortestPathForRobot region) (region ^. robots)

    findShortestPathForRobot :: Region -> Point2d -> Int
    findShortestPathForRobot region robot = pathLength
      where
        Just (pathLength, path) = dijkstraAssoc nfn gfn robot
        nfn = map (,1) . filter (isValid region) . point2dNeighbours
        gfn = (`elem` (region ^. shelters))
        isValid region p = inBounds (region ^. grid) p && not (isObstacle region p)
        isObstacle region (x, y) = (region ^. grid) ! (x, y) == '#'

part2 :: [Region] -> String
part2 = show . product . map findShortestPathForAllRobots
  where
    findShortestPathForAllRobots :: Region -> Int
    findShortestPathForAllRobots region = pathLength
      where
        Just (pathLength, path) = aStarAssoc nfn hfn gfn (region ^. robots)
        nfn robots = map (,1) $ catMaybes [moveRobots robots dxy | dxy <- [(0, -1), (0, 1), (-1, 0), (1, 0)]]
        moveRobots robots (dx, dy) =
          let next = map moveRobotIfPossible robots
           in if all (isValid region) next
                then Just next
                else Nothing
          where
            moveRobotIfPossible (x, y) =
              let p' = (x + dx, y + dy)
               in if isValid region p'
                    then p'
                    else (x, y)
        hfn robots = maximum $ zipWith manhattanDistance robots (region ^. shelters)
        gfn = all (`elem` (region ^. shelters))
        isValid region p = inBounds (region ^. grid) p && not (isObstacle region p)
        isObstacle region (x, y) = (region ^. grid) ! (x, y) == '#'
