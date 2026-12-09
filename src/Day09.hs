module Day09 where

import Common hiding (Direction)
import Control.Monad.State
import Data.Map.Strict qualified as M
import Data.Set qualified as S
import Inputs (InputType (..), readInput)

type Board = M.Map Point2d (S.Set Point2d)

data Connection = Required | Impossible | Unknown
  deriving (Eq, Show)

data Direction = U | D | L | R
  deriving (Eq, Show, Ord)

opposite :: Direction -> Direction
opposite U = D
opposite D = U
opposite L = R
opposite R = L

move :: Point2d -> Direction -> Point2d
move (r, c) = \case
  U -> (r - 1, c)
  D -> (r + 1, c)
  L -> (r, c - 1)
  R -> (r, c + 1)

directions :: Char -> [Direction]
directions = \case
  '|' -> [U, D]
  '-' -> [L, R]
  'F' -> [D, R]
  '7' -> [D, L]
  'L' -> [U, R]
  'J' -> [U, L]
  '.' -> [U, D, L, R]
  _ -> []

cost :: Char -> Int
cost = \case
  '|' -> 2
  '-' -> 3
  'F' -> 5
  '7' -> 7
  'L' -> 11
  'J' -> 13
  _ -> 0

day09SampleInput, day09ActualInput :: IO (Maybe String)
day09SampleInput = readInput Sample 9
day09ActualInput = readInput Actual 9

-- >>> day09
-- (("290521","662985"),("8071106047","8727748322"))

day09 :: IO ((String, String), (String, String))
day09 = do
  s <- maybe ("", "") solve <$> day09SampleInput
  a <- maybe ("", "") solve <$> day09ActualInput
  return (s, a)

solve :: String -> (String, String)
solve input = (printTime p1, printTime p2)
  where
    p0 = parseInput input
    traceCount = M.size (M.filter (not . S.null) p0)
    p1 = printTraces True traceCount p0
    p2 = printTraces False traceCount p1

parseInput :: String -> Board
parseInput input = M.map (S.filter (`M.member` board)) board
  where
    board = M.fromList do
      (r, line) <- zip [0 ..] (lines input)
      (c, v) <- zip [0 ..] line
      let p = (r, c)
      let ns = map (move p) (directions v)
      return (p, S.fromList ns)

printTraces :: Bool -> Int -> Board -> Board
printTraces isPart1 traceCount = iter
  where
    iter board
      | board == next = board
      | otherwise = iter next
      where
        next = execState (go (M.keys board)) board

    go :: [Point2d] -> State Board ()
    go [] = pure ()
    go (k : ks) = do
      board <- get
      let v = board M.! k

      if S.size v == 2
        then go ks
        else do
          let v' = S.filter (\q -> k `S.member` (board M.! q)) v
              dn = S.filter ((== 2) . S.size . (board M.!)) v'

              v'' =
                if isPart1
                  then if S.size dn == 2 then dn else v'
                  else removeIncompleteLoops board traceCount k v' dn

              dn' = S.filter (`S.member` v'') dn

              vFinal =
                if S.size dn' == 2 then dn' else v''

          modify (M.insert k vFinal)
          go ks

followResolved :: Board -> Point2d -> Point2d -> Point2d
followResolved board a b
  | S.size neighbours /= 2 = b
  | otherwise =
      case S.toList (S.delete a neighbours) of
        [next] -> followResolved board b next
        _ -> b
  where
    neighbours = board M.! b

removeIncompleteLoops :: Board -> Int -> Point2d -> S.Set Point2d -> S.Set Point2d -> S.Set Point2d
removeIncompleteLoops board traceCount p candidates required =
  foldl checkFrom candidates (ordered required)
  where
    ordered ns =
      filter (`S.member` ns) [move p U, move p D, move p L, move p R]

    checkFrom current a
      | a `S.notMember` current = current
      | otherwise = foldl (checkTo a) current (ordered current)

    checkTo a current b
      | a == b = current
      | wouldFormIncompleteLoop board traceCount p a b =
          S.delete b current
      | otherwise = current

wouldFormIncompleteLoop :: Board -> Int -> Point2d -> Point2d -> Point2d -> Bool
wouldFormIncompleteLoop board traceCount p start target =
  walk p start 2 S.empty
  where
    walk previous current count visited
      | current == target = count < traceCount
      | current `S.member` visited = False
      | otherwise =
          case S.toList (S.delete previous (board M.! current)) of
            [next] ->
              walk current next (count + 1) (S.insert current visited)
            _ -> False

tileFor :: Point2d -> S.Set Point2d -> Maybe Char
tileFor p ns =
  lookup
    ns
    [ (S.fromList [move p U, move p D], '|'),
      (S.fromList [move p L, move p R], '-'),
      (S.fromList [move p D, move p R], 'F'),
      (S.fromList [move p D, move p L], '7'),
      (S.fromList [move p U, move p R], 'L'),
      (S.fromList [move p U, move p L], 'J')
    ]

printTime :: Board -> String
printTime board =
  show $
    sum
      [ cost tile * (1 + fromIntegral r + fromIntegral c * 1000)
      | (p@(r, c), ns) <- M.toList board,
        Just tile <- [tileFor p ns]
      ]
