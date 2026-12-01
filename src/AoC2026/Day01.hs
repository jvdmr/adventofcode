{-# LANGUAGE FlexibleInstances, TypeSynonymInstances, FlexibleContexts #-}
module AoC2026.Day01
  ( part1
  , part2
  , tests
  ) where

import Prelude hiding (foldl) -- use foldl' instead of foldl

import Data.List (sortOn, sort, group)

import AoC (Solver, Tests)
import AoC.Util (multiply)

leastCommon :: [Int] -> [Int]
leastCommon = map head . sortOn length . group . sort

part1 :: Solver
part1 = show . multiply . take 3 . reverse . leastCommon . map read . lines

part2 :: Solver
part2 = show . multiply . take 3 . leastCommon . map read . lines

tests :: Tests
tests =
  [ show . length . lines
  , show . take 3 . reverse . leastCommon . map read . lines
  , show . multiply . take 3 . reverse . leastCommon . map read . lines
  ]

