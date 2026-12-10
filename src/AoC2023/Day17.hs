{-# LANGUAGE FlexibleInstances, TypeSynonymInstances, FlexibleContexts, MultiParamTypeClasses #-}
module AoC2023.Day17
  ( part1
  , part2
  ) where

import Data.List (sort)
import Data.Map (Map (..), toList, keys, fromList, insert, (!))

import AoC (Solver)
import AoC.Grid (Grid (..), Coord (..), coords, inGrid, mapG, maxCoord, (#!))
import AoC.Dijkstra

data Direction = H | V | Q
  deriving (Show, Eq, Ord)

type Block = (Coord, Direction)

type Lines = Map Block Distance

type Graph = Map Block Lines

-- <!-- Dijkstra stuff
instance GName Block
instance GGraph Graph Block where
  edges graph n = toList $ graph ! n
  nodes = keys
-- -->

gridNeighbors :: [Int] -> Grid Int -> Direction -> Coord -> Lines
gridNeighbors boundaries g V (x, y) = fromList [(((x', y), H), Dist d) |
  x' <- map (x +) boundaries,
  d <- [sum $ map (g #!) [(x'', y) | x'' <- [min x x'..max x x'], x'' /= x]],
  inGrid g (x', y)]
gridNeighbors boundaries g H (x, y) = fromList [(((x, y'), V), Dist d) |
  y' <- map (y +) boundaries,
  d <- [sum $ map (g #!) [(x, y'') | y'' <- [min y y'..max y y'], y'' /= y]],
  inGrid g (x, y')]
gridNeighbors _ g Q (x, y) = fromList [(((x, y), d), Dist 0) | d <- [H, V]]

graphify :: [Int] -> Grid Int -> Graph
graphify boundaries g = fromList [((c, dir), gridNeighbors boundaries g dir c) | c <- coords g, dir <- [H, V]]

readInt :: Char -> Int
readInt c = read [c]

heatloss :: [Int] -> Grid Int -> Int
heatloss boundaries g = d
  where gg = insert ((0, 0), Q) (gridNeighbors boundaries g Q (0, 0)) $ graphify boundaries g
        dg :: Block -> Distance
        dg = dijkstra gg ((0, 0), Q)
        (Dist d) = minimum $ map dg [(maxCoord g, d) | d <- [V, H]]

part1 :: Solver
part1 = show . heatloss boundaries . mapG readInt . Grid . lines
  where boundaries = reverse $ sort $ concat [[i, -i] | i <- [1..3]]

part2 :: Solver
part2 = show . heatloss boundaries . mapG readInt . Grid . lines
  where boundaries = reverse $ sort $ concat [[i, -i] | i <- [4..10]]

