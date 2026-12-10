module Day10 where

import Algorithm.Search
import Common
import Control.Monad (guard)
import Control.Parallel.Strategies (parMap, rseq)
import Data.List (sort)
import Data.List.Split (splitOn)
import Data.Map.Strict qualified as M
import Data.Sequence (Seq (..), (|>))
import Data.Sequence qualified as Seq
import Data.Set qualified as S
import Inputs (InputType (..), readInput)

data Robot = Robot
  { position :: Point2d,
    shelter :: Point2d
  }
  deriving (Show, Eq)

type Walls = S.Set Point2d

data Region = Region
  { robots :: [Robot],
    walls :: Walls
  }
  deriving (Show)

validRobot :: Region -> Point2d -> Bool
validRobot Region {..} p = p `S.notMember` walls

day10SampleInput, day10ActualInput :: IO (Maybe String)
day10SampleInput = readInput Sample 10
day10ActualInput = readInput Actual 10

day10 :: IO ((String, String), (String, String))
day10 = do
  s <- maybe ("", "") solve <$> day10SampleInput
  a <- maybe ("", "") solve <$> day10ActualInput
  return (s, a)

-- >>> day10
-- (("48384","11424"),("53973319680","1120801500"))

solve :: String -> (String, String)
solve (parseInput -> input) = (part1 input, part2 input)

parseInput :: String -> [Region]
parseInput = map parseGrid . splitOn "\n\n"

parseGrid :: String -> Region
parseGrid input = Region (zipWith Robot robots shelters) walls
  where
    g :: M.Map Char [Point2d]
    g = M.fromListWith (++) do
      (r, line) <- zip [0 ..] (lines input)
      (c, cell) <- zip [0 ..] line
      return (cell, [(r, c)])

    robots = sort $ g M.! '@'
    shelters = sort $ g M.! 'S'
    walls = S.fromList $ g M.! '#'

part1 :: [Region] -> String
part1 = show . product . map findShortestPathForRobots
  where
    findShortestPathForRobots :: Region -> Int
    findShortestPathForRobots region = sum $ map ((ds M.!) . position) $ robots region
      where
        ds = distanceToShelters region

part2 :: [Region] -> String
part2 = show . product . parMap rseq findShortestPathForRobots
  where
    findShortestPathForRobots :: Region -> Int
    findShortestPathForRobots region = pathLength
      where
        robotsInitalPositions = map position $ robots region
        ds = distanceToShelters region
        inShelter !robot = robot `elem` map shelter (robots region)

        Just (pathLength, _) = aStarAssoc nfn hfn gfn robotsInitalPositions

        nfn !robots = map ((,1) . moveRobots robots) [(0, -1), (0, 1), (-1, 0), (1, 0)]

        moveRobots :: [Point2d] -> Point2d -> [Point2d]
        moveRobots !robots (dx, dy) = if or (zipWith (/=) robots nextRobots) then nextRobots else robots
          where
            nextRobots = map moveRobotIfPossible robots
            moveRobotIfPossible (r, c) = if validRobot region robot' then robot' else (r, c)
              where
                robot' = (r + dx, c + dy)

        hfn = maximum . map (ds M.!)
        gfn = all inShelter

distanceToShelters :: Region -> M.Map Point2d Int
distanceToShelters Region {..} = M.unions $ map (M.fromList . go S.empty . Seq.singleton . (,0) . shelter) robots
  where
    go :: S.Set Point2d -> Seq (Point2d, Int) -> [(Point2d, Int)]
    go _ Seq.Empty = []
    go visited ((p, d) :<| rest) = (p, d) : go visited' next
      where
        visited' = S.insert p visited
        neighbours = map (,d + 1) $ filter ((`S.notMember` visited) <&> (`S.notMember` walls)) $ point2dNeighbours p
        next = rest <> Seq.fromList neighbours
