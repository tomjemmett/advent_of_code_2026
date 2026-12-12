{-# LANGUAGE TemplateHaskell #-}

module Day12 where

import Algorithm.Search
import Common
import Control.Lens
import Control.Parallel.Strategies
import Data.HashMap.Strict qualified as M
import Data.HashSet qualified as S
import Data.Hashable (Hashable, hashWithSalt)
import Data.Maybe (catMaybes, mapMaybe)
import Data.Tuple (swap)
import Inputs (InputType (..), readInput)
import Text.Parsec qualified as P

data Vertex = VLeft | VRight | VTop | VBottom deriving (Show, Eq, Enum, Ord)

instance Hashable Vertex where
  hashWithSalt s = hashWithSalt s . fromEnum

data Room = Room
  { _recursive :: M.HashMap Point2d Char,
    _graph :: M.HashMap Vertex [(Vertex, Integer)]
  }
  deriving (Show)

makeLenses ''Room

data Rooms = Rooms
  { _rooms :: M.HashMap Char Room,
    _doors :: M.HashMap Vertex Point2d
  }
  deriving (Show)

makeLenses ''Rooms

day12SampleInput, day12ActualInput :: IO (Maybe String)
day12SampleInput = readInput Sample 12
day12ActualInput = readInput Actual 12

day12 :: IO ((String, String), (String, String))
day12 = do
  s <- maybe ("", "") solve <$> day12SampleInput
  a <- maybe ("", "") solve <$> day12ActualInput
  return (s, a)

-- >>> day12
-- (("19472200",""),("940915655951060",""))

solve :: String -> (String, String)
solve (parseInput -> initialRooms) = (show ans, "")
  where
    rs = iterate grow initialRooms
    Just ans = (rs !! 9) ^? rooms . ix 'T' . graph . ix VLeft . ix 0 . _2

parseInput :: String -> Rooms
parseInput = buildRooms . parse (P.many1 p)
  where
    p = do
      room <- P.string "Room \"" *> P.alphaNum <* lexeme (P.string "\":")
      recursive <- M.fromList <$> pGrid P.alphaNum <* P.spaces
      mundane <- S.fromList . map fst . filter ((== '.') . snd) <$> pGrid (P.oneOf ".#")
      P.spaces

      pure (room, (recursive, mundane))

    pGrid chars = do
      lines <- P.many1 (P.many1 chars <* P.endOfLine)
      pure
        [ ((r, c), v)
        | (r, line) <- zip [0 ..] lines,
          (c, v) <- zip [0 ..] line
        ]

buildRoom :: M.HashMap Vertex Point2d -> M.HashMap Point2d Char -> S.HashSet Point2d -> Room
buildRoom ds recursive mundane = Room recursive grid
  where
    size = maximum $ map fst $ S.toList mundane
    grid =
      M.fromListWith (++) $
        catMaybes [getEdge f t | f <- M.toList ds, t <- M.toList ds, fst f /= fst t]
    getEdge (from, f) (to, t) = case dijkstraAssoc nfn gfn f of
      Just (p, _) -> Just (from, [(to, p)])
      Nothing -> Nothing
      where
        nfn = map (,1) . filter (`S.member` mundane) . point2dNeighbours
        gfn = (==) t

buildRooms :: [(Char, (M.HashMap Point2d Char, S.HashSet Point2d))] -> Rooms
buildRooms rs = Rooms rs' ds
  where
    size = succ $ maximum $ map fst $ M.keys $ fst $ snd $ head rs
    ds = roomDoors size
    rs' = M.fromList $ map (\(k, (r, m)) -> (k, buildRoom ds r m)) rs

roomDoors :: Int -> M.HashMap Vertex Point2d
roomDoors size =
  M.fromList
    [ (VLeft, (mid, 0)),
      (VTop, (0, mid)),
      (VRight, (mid, size - 1)),
      (VBottom, (size - 1, mid))
    ]
  where
    mid = size `div` 2

grow :: Rooms -> Rooms
grow rs = rs & rooms %~ M.mapWithKey updateRoom
  where
    ds = M.toList $ rs ^. doors

    updateRoom :: Char -> Room -> Room
    updateRoom k r = r & graph .~ updateGraph k

    updateGraph :: Char -> M.HashMap Vertex [(Vertex, Integer)]
    updateGraph k =
      M.fromList
        [ (from, mapMaybe (getEdge k from f) ds)
        | (from, f) <- ds
        ]

    getEdge ::
      Char ->
      Vertex ->
      Point2d ->
      (Vertex, Point2d) ->
      Maybe (Vertex, Integer)
    getEdge parent from startPos (to, endPos) =
      case dijkstraAssoc vertexNeighbours isGoal (from, startPos) of
        Just (cost, _) -> Just (to, cost - 1)
        Nothing -> Nothing
      where
        Just parentRecursive = rs ^? rooms . ix parent . recursive

        goal = moveViaEdge endPos to
        isGoal :: (Vertex, Point2d) -> Bool
        isGoal = (== goal)

        vertexNeighbours :: (Vertex, Point2d) -> [((Vertex, Point2d), Integer)]
        vertexNeighbours (entry, pos) =
          if pos `M.member` parentRecursive
            then map move edges
            else []
          where
            k = parentRecursive M.! pos
            Just g = rs ^? rooms . ix k . graph
            edges = M.findWithDefault [] entry g
            move (exit, cost) = (moveViaEdge pos exit, cost + 1)

        moveViaEdge :: Point2d -> Vertex -> (Vertex, Point2d)
        moveViaEdge (r, c) = \case
          VLeft -> (VRight, (r, c - 1))
          VRight -> (VLeft, (r, c + 1))
          VTop -> (VBottom, (r - 1, c))
          VBottom -> (VTop, (r + 1, c))
