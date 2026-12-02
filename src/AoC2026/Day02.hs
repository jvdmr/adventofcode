{-# LANGUAGE FlexibleInstances, TypeSynonymInstances, FlexibleContexts #-}
module AoC2026.Day02
  ( part1
  , part2
  , tests
  ) where

import Prelude hiding (foldl) -- use foldl' instead of foldl

import Data.Map (fromList, (!))
import Data.List (sortOn)

import AoC (Solver, Tests)
import AoC.Util (takeUntil, ignoreInput)

waypoints :: [Char]
waypoints = "roygbv"

dist :: Char -> Char -> Int
dist a b = length $ takeUntil (== b) $ tail $ dropWhile (/= a) $ waypoints ++ waypoints

distance :: [Char] -> Int
distance = (!) distance' . take 2
  where distance' = fromList $ concat $ map distance'' waypoints
        distance'' c = map (distance''' c) waypoints
        distance''' a' b' = ([a', b'], dist a' b')

totalDistance :: [Char] -> Int
totalDistance [] = 0
totalDistance [_] = 0
totalDistance wps = (distance wps) + (totalDistance $ tail wps)

startAt :: Char -> [Char] -> [Char]
startAt c wps = c:wps

part1 :: Solver
part1 = show . totalDistance . startAt 'r' . head . lines

rearrange :: [Char] -> [Char]
rearrange [] = []
rearrange [c] = [c]
rearrange (c:cs) = c:rearrange (reverse $ sortOn (dist c) cs)

part2 :: Solver
part2 = show . totalDistance . rearrange . startAt 'r' . head . lines

tests :: Tests
tests =
  [ show . length . lines
  , ignoreInput $ show $ distance "rr"
  , ("Test part 1: \n" ++) . show . map (totalDistance . startAt 'r') . take 4 . lines
  , ("Test part 2: \n" ++) . show . map (totalDistance . rearrange . startAt 'r') . drop 4 . lines
  ]

