{-# LANGUAGE FlexibleInstances, TypeSynonymInstances, FlexibleContexts #-}
module AoC2026.Day09
  ( part1
  , part2
  , tests
  ) where

import Prelude hiding (foldl) -- use foldl' instead of foldl

import Data.List (intercalate)
import Data.List.Split (splitOn)

import AoC (Solver, Tests)
import AoC.Grid (Coord (..), Direction (..), Grid (..), backwards, coordsWhere', go, inGrid, mapCoords, mapSomeCoords, mapG, ungrid, (#!))
import AoC.Util (andF)

import AoC.Trace (idtrace)

data Tile = Obstruction
          | Damaged
          | Trace [Direction]
  deriving (Eq)

instance Show Tile where
  show Obstruction = "#"
  show Damaged = "."
  show (Trace ds) | elem U ds && elem D ds = "|"
                  | elem R ds && elem L ds = "-"
                  | elem D ds && elem R ds = "F"
                  | elem D ds && elem L ds = "7"
                  | elem U ds && elem R ds = "L"
                  | elem U ds && elem L ds = "J"

type PCB = Grid Tile

parseTile :: Char -> Tile
parseTile '#' = Obstruction
parseTile '.' = Damaged
parseTile '|' = Trace [U, D]
parseTile '-' = Trace [R, L]
parseTile 'F' = Trace [D, R]
parseTile '7' = Trace [D, L]
parseTile 'L' = Trace [U, R]
parseTile 'J' = Trace [U, L]

connects' :: Direction -> Tile -> Bool
connects' _ Obstruction = False
connects' _ Damaged = True
connects' d (Trace ds) = elem (backwards d) ds

connects :: PCB -> Coord -> Direction -> Bool
connects pcb c d = connects' d $ pcb #! go d c

findTraces :: PCB -> PCB
findTraces pcb | length candidates == 0 = pcb
               | otherwise = findTraces $ idtrace $ mapSomeCoords convert pcb candidates
  where candidates = coordsWhere' candidate pcb
        candidate c = pcb #! c == Damaged && 2 == length (connections c)
        connections c = let conns = filter (flip andF [inGrid pcb . flip go c, connects pcb c]) [U, R, D, L]
                            in if length conns == 2
                                  then conns
                                  else filter ((/= Damaged) . (#!) pcb . flip go c) conns
        convert c = Trace $ connections c

baseTileTime :: Tile -> Int
baseTileTime (Trace ds) | elem U ds && elem D ds = 2
                        | elem R ds && elem L ds = 3
                        | elem D ds && elem R ds = 5
                        | elem D ds && elem L ds = 7
                        | elem U ds && elem R ds = 11
                        | elem U ds && elem L ds = 13
baseTileTime _ = 0

printTileTime :: Coord -> Tile -> Int
printTileTime (x, y) t = baseTileTime t * (1 + y + x * 1000)

printTime :: PCB -> Int
printTime pcb = sum $ concat $ ungrid $ mapCoords print pcb
  where print c = printTileTime c $ pcb #! c

part1 :: Solver
part1 = show . printTime . findTraces . idtrace . mapG parseTile . Grid . head . splitOn [""] . lines

part2 :: Solver
part2 = ("Not yet solved!\n" ++) . show . length . lines

tests :: Tests
tests =
  [ show . length . lines
  , intercalate "\n" . map (show . printTime . findTraces . idtrace . mapG parseTile . Grid) . splitOn [""] . lines
  ]

