{-# LANGUAGE FlexibleInstances, TypeSynonymInstances, FlexibleContexts, MultiParamTypeClasses #-}
module AoC2026.Day10
  ( part1
  , part2
  , tests
  ) where

import Prelude hiding (foldl) -- use foldl' instead of foldl

import Data.List (sort, sortOn)
import Data.List.Split (splitOn)

import AoC (Solver, Tests)
import AoC.Grid (Coord (..), Direction (..), Grid (..), add, coordsWhere, go, mapG, mapCoords, neg, (#!))
import AoC.Dijkstra (Distance (..), GGraph (..), GName (..), dijkstra, aStar)
import AoC.Util (cartesianList, multiply)

import AoC.Trace (rtrace2, trace)

data Tile = Path
          | Crystal
          | Robot
          | Shelter
  deriving (Eq)

instance Show Tile where
  show Path = "  "
  show Crystal = "💎"
  show Robot = "🤖"
  show Shelter = "🏠"

type Region = Grid Tile

parseTile :: Char -> Tile
parseTile '.' = Path
parseTile '#' = Crystal
parseTile '@' = Robot
parseTile 'S' = Shelter

type Robot = Coord

robots :: Region -> [Robot]
robots = coordsWhere ((==) Robot)

shelters :: Region -> [Coord]
shelters = coordsWhere ((==) Shelter)

-- <!-- Dijkstra stuff
instance GName Coord
instance GGraph Region Coord where
  nodes = coordsWhere ((/=) Crystal)
  edges region c = map (flip (,) 1) $ filter ((/=) Crystal . (#!) region) $ map (flip go c) [U, R, D, L]
-- -->

distances1 :: Region -> [Distance]
distances1 region = map (head . sort . flip map ss . d) $ robots region
  where ss = shelters region
        d robot = dijkstra region robot

part1 :: Solver
part1 = show . multiply . map (sum . distances1 . mapG parseTile . Grid) . splitOn [""] . lines

type CombinedPosition = (Int, [Coord])

combinePositions :: [Coord] -> CombinedPosition
combinePositions cs = (length cs, cs)

moveRobot :: Region -> Direction -> Robot -> Robot
moveRobot region direction robot | region #! destination /= Crystal = destination
                                 | otherwise = robot
  where destination = go direction robot

moveRobots :: Region -> CombinedPosition -> Direction -> CombinedPosition
moveRobots region (n, rs) direction = (n, map (moveRobot region direction) rs)

traceRegion :: Region -> CombinedPosition -> CombinedPosition
traceRegion region (n, rs) = trace (region' ++ "\n -> " ++ t) (n, rs)
  where region' = show $ mapCoords robotPos region
        t = show $ manhattanDistance region ((n, rs), Dist $ -1)
        robotPos c | elem c rs = Robot
                   | region #! c == Robot = Path
                   | otherwise = region #! c

totalDistance :: Region -> CombinedPosition -> Distance
totalDistance region (_, rs) | ss == rs = Dist 0
                             | otherwise = sum $ distances1 region'
  where region' = mapCoords robotPos region
        ss = shelters region
        robotPos c | elem c rs = Robot
                   | region #! c == Robot = Path
                   | otherwise = region #! c

manhattanDistance :: Region -> (CombinedPosition, Distance) -> Int
manhattanDistance region ((_, rs), Dist n) | ss == rs = n
                                           | otherwise = (+) n $ sum $ map (uncurry (+)) $ zipWith (add . neg) rs ss
  where ss = shelters region
        robotPos c | elem c rs = Robot
                   | region #! c == Robot = Path
                   | otherwise = region #! c

-- <!-- Dijkstra stuff
instance GName CombinedPosition
instance GGraph Region CombinedPosition where
  nodes region = let n = length $ robots region in map combinePositions $ cartesianList $ take n $ repeat $ coordsWhere ((/=) Crystal) region
  edges region rs = map (flip (,) 1) $ filter (/= rs) $ map (moveRobots region $ traceRegion region rs) [U, R, D, L]
-- -->

distances2 :: Region -> Distance
distances2 region = aStar (sortOn $ manhattanDistance region) region start end
  where start = combinePositions $ robots region
        end = combinePositions $ shelters region

part2 :: Solver
part2 = show . multiply . map (distances2 . mapG parseTile . Grid) . splitOn [""] . lines

allCombinedPositions :: Region -> [CombinedPosition]
allCombinedPositions region = nodes region

tests :: Tests
tests =
  [ show . length . lines
  , show . map (length . allCombinedPositions . mapG parseTile . Grid) . splitOn [""] . lines
  ]

