{-# LANGUAGE FlexibleInstances, TypeSynonymInstances, FlexibleContexts, TypeFamilies #-}
module AoC2024.Day20
  ( part1
  , part2
  , tests
  ) where

import Prelude hiding (foldl) -- use foldl' from Data.List if you need foldl
import Data.List (nub, nubBy, sortBy, groupBy)
import Data.Ord (comparing)

import AoC (Solver, Tests)
import AoC.Util (($>), ($<), equating)
import AoC.Grid
import AoC.Dijkstra
import AoC.Bfs (bfs)
import AoC.Trace

data Cheated = Fair | Cheating Int | Cheated
  deriving (Show)

instance Eq Cheated where
  Fair == Fair = True
  Cheated == Cheated = True
  (Cheating _) == (Cheating _) = True
  _ == _ = False

instance Ord Cheated where
  compare Fair Fair = EQ
  compare Fair _ = GT
  compare (Cheating a) (Cheating b) = compare a b
  compare (Cheating _) Fair = LT
  compare (Cheating _) Cheated = GT
  compare Cheated Cheated = EQ
  compare Cheated _ = LT

type Path = (Cheated, Coord Int)

isFair :: Path -> Bool
isFair (Fair, _) = True
isFair _ = False

isCheating :: Path -> Bool
isCheating (Cheating _, _) = True
isCheating _ = False

isCheated :: Path -> Bool
isCheated (Cheated, _) = True
isCheated _ = False

data Floor = Space | Wall
  deriving (Eq)

instance Show Floor where
  show Space = " "
  show Wall = "#"

fromChar :: Char -> Floor
fromChar '#' = Wall
fromChar _ = Space

type CheatLength = Int
type Maze = (CheatLength, Grid Floor)

maze :: CheatLength -> [String] -> Maze
maze l = (,) l . mapG fromChar . Grid

isPath :: Maze -> Path -> Bool
isPath (_, g) (Cheating _, _) = True
isPath (_, g) (_, c) = Wall /= g ! c

cheatingNeighbors :: Maze -> Path -> [Path]
cheatingNeighbors (l, g) (Cheating n, c) | n >= l = []
                                         | otherwise = map cheating $ filter (inGrid g) $ map (flip go c) [U, R, D, L]
  where cheating nb | isPath (l, g) (Cheated, nb) = (Cheated, nb)
                    | otherwise = (Cheating $ n + 1, nb)
cheatingNeighbors _ _ = []

instance GName Path
instance GGraph Maze where
  type GNodeName Maze = Path
  nodes g = filter (isPath g) [(cheated, path) | path <- coords $ snd g, cheated <- ([Fair, Cheated] ++ map Cheating [1..(fst g - 1)])]
  edges g (Cheating n, c) = filter (isCheated . fst) $ map (($>) Dist) $ bfs (cheatingNeighbors g) (Cheating n, c)
  --[((True, c'), 1) | c' <- map (flip go c) [U, R, D, L], inGrid g c', isPath g (False, c')]
  edges g (Fair, c) = [((if isPath g (Fair, c') then Fair else Cheating 1, c'), 1) | c' <- map (flip go c) [U, R, D, L]]
  edges g (Cheated, c) = filter (isPath g . fst) [((Cheated, c'), 1) | c' <- map (flip go c) [U, R, D, L], inGrid (snd g) c']

findSE :: CheatLength -> Cheated -> [String] -> ((Maze, Path), Path)
findSE l cheated ss = ((g, (Fair, f 'S')), (cheated, f 'E'))
  where f c = head $ filter ((==) c . (!) gc) $ coords gc
        g = maze l ss
        gc = Grid ss

countCheats :: [((Path, Path), Distance)] -> String
countCheats cs = "There are " ++ show (length cs) ++ " cheats that save "

dijkstraCheats :: Distance -> Maze -> Path -> Path -> [(Path, Path)]
dijkstraCheats minCheat graph a b = map fst $ concat $ map (ftrace countCheats) $ groupBy (equating snd) $ sortBy (comparing snd)$ filter cheatNode cheatedSE
  where da = dijkstra graph a
        db = dijkstra graph b
        dist = sidtrace "no-cheat distance: " $ da b
        cheatedSE = nubBy (equating fst) $ concat $ map transformCheats $ zip cheating $ map (edges graph) cheating
        transformCheats (a, bs) = map (($<) ((,) a) . transformCheated) bs
        transformCheated ((Cheated, b), d) = ((Fair, b), d)
        cheating = filter isCheating $ nub $ map fst $ concat $ map (edges graph) fair
        fair = filter isFair $ nodes graph
        cheatNode ((a, b), d) = dist - (da a + db b + d) >= minCheat
--         cheatNode ((a, b), d) = dist - (sidtrace ("da " ++ show a ++ ": ") (da a) + sidtrace ("db " ++ show b ++ ": ") (db b) + d) >= minCheat

tests :: Tests
tests =
  [ show . length . lines
  , show . uncurry (uncurry dijkstra) . findSE 2 Fair . lines
  , show . uncurry (uncurry dijkstra) . findSE 2 Cheated . lines
  , show . uncurry (uncurry $ dijkstraCheats 1) . findSE 2 Fair . lines
  , show . length . uncurry (uncurry $ dijkstraCheats 1) . findSE 2 Fair . lines
  , show . length . uncurry (uncurry $ dijkstraCheats 50) . findSE 20 Fair . lines
  ]

part1 :: Solver
part1 = show . length . uncurry (uncurry $ dijkstraCheats 100) . findSE 2 Fair . lines

part2 :: Solver
part2 = show . length . uncurry (uncurry $ dijkstraCheats 100) . findSE 20 Fair . lines

