{-# LANGUAGE FlexibleInstances, TypeSynonymInstances, FlexibleContexts #-}
module AoC2026.Day03
  ( part1
  , part2
  , tests
  ) where

import Prelude hiding (foldl) -- use foldl' instead of foldl

import Data.List (intercalate)

import AoC (Solver, Tests)
import AoC.Grid (Grid (..), Coord (..), (!), add, coordsWhere', neg, inGrid)
import AoC.Text (paragraphs)
import AoC.Util (count, combinationsWith)

type Vector = Coord Int

vector :: Coord Int -> Coord Int -> Vector
vector a b = add b $ neg a

rotateV :: Vector -> Vector
rotateV (x, y) = (-y, x)

type Line = (Coord Int, Vector)

line :: Coord Int -> Coord Int -> Line
line a b = (a, vector a b)

end :: Line -> Coord Int
end (a, v) = add a v

rotate :: Line -> Line
rotate (a, v) = (a, rotateV v)

move :: Line -> Coord Int -> Line
move (a, v) b = (b, v)

isTree :: Grid Char -> Coord Int -> Bool
isTree g c = inGrid g c && '#' == g ! c

square :: Grid Char -> Line -> Bool
square g ab = isTree g c && isTree g d
  where b = end ab -- b is already a tree, otherwise there would be no ab
        ad = rotate ab
        d = end ad
        dc = move ab d
        c = end $ dc

squares :: (Line -> Bool) -> Grid Char -> Int
squares lineFilter g = count (square g) $ filter lineFilter $ combinationsWith line $ coordsWhere' (isTree g) g

horizontal :: Line -> Bool
horizontal (_, (_, 0)) = True
horizontal _ = False

part1 :: Solver
part1 = show . squares horizontal . Grid . head . paragraphs

downAndRight :: Line -> Bool
downAndRight (_, (x, y)) = x > 0 && y >= 0

part2 :: Solver
part2 = show . squares downAndRight . Grid . head . paragraphs

tests :: Tests
tests =
  [ show . length . paragraphs
  , intercalate "\n\n" . map (show . Grid) . paragraphs
  , intercalate "\n\n" . map (show . squares horizontal . Grid) . paragraphs
  , intercalate "\n\n" . map (show . squares downAndRight . Grid) . paragraphs
  ]

