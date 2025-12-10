{-# LANGUAGE FlexibleInstances, TypeSynonymInstances, FlexibleContexts #-}
module AoC2025.Day10
  ( part1
  , part2
  , tests
  ) where

import Prelude hiding (foldl) -- use foldl' instead of foldl
import Data.List (transpose, sortOn)

import AoC (Solver, Tests)
import AoC.Bfs (bfs, NeighborFunction)
import AoC.Text (csl)

import AoC.Trace (sidtrace, ftrace, showGrid)

type BlinkenLights = [Bool]
type Button = [Int]
type Buttons = [Button]
type Joltages = [Int]

data Machine = Machine
  { expectedState::BlinkenLights
  , state::BlinkenLights
  , buttons::Buttons
  , expectedJoltages::Joltages
  }
  deriving (Show, Eq)

-- just cut off the first and last element/char
unwrap :: [a] -> [a]
unwrap (_:rst) = init rst

parseBlinkenLights :: String -> BlinkenLights
parseBlinkenLights = map (== '#') . unwrap

parseButton :: String -> Button
parseButton = map read . csl . unwrap

parseButtons :: [String] -> Buttons
parseButtons = map parseButton

parseJoltages :: String -> Joltages
parseJoltages = map read . csl . unwrap

machine :: [String] -> Machine
machine machineDesc = Machine
  { expectedState = es
  , state = take (length es) $ repeat False
  , buttons = parseButtons $ init $ tail machineDesc
  , expectedJoltages = js
  }
  where es = parseBlinkenLights $ head machineDesc  -- expected state
        js = parseJoltages $ last machineDesc

type NextStatesFunction = NeighborFunction Machine

flipLight :: BlinkenLights -> Int -> BlinkenLights
flipLight (l:ls) 0 = (not l):ls
flipLight (l:ls) n = l:flipLight ls (n - 1)

pressLightsButton :: Machine -> Button -> Machine
pressLightsButton m b = m { state = (foldl' flipLight (state m) b) }

started :: Machine -> Bool
started m = state m == expectedState m

nextLightStates :: NextStatesFunction
nextLightStates m = map (pressLightsButton m) $ buttons m

startMachine :: Machine -> Int
startMachine = snd . head . dropWhile (not . started . fst) . bfs nextLightStates

part1 :: Solver
part1 = show . sum . map (startMachine . machine . words) . lines

-- Part 2
-- vector/matrix solving using Gauss elimination

type ButtonVector = Joltages

buttonVector :: Joltages -> Button -> ButtonVector
buttonVector js b = map raisesJoltage $ take (length js) [0..]
  where raisesJoltage i | elem i b = 1
                        | otherwise = 0

type GaussMatrix a = [a]

sortEchelon :: (Num a, Eq a) => GaussMatrix [a] -> GaussMatrix [a]
sortEchelon gm = sortOn (length . takeWhile (== 0) . tail) gm

gaussSolved :: (Num a, Eq a) => GaussMatrix [a] -> Bool
gaussSolved = all ((== 1) . length . filter (/= 0)) . tail . transpose

modify :: (Num a, Eq a, Ord a, Integral a) => [a] -> [a] -> [a]
modify d v = fixSign $ zipWith subtract d v
  where subtract dt vt = vt - (factor * dt)
        fixSign v | 0 < (head $ dropWhile (== 0) $ tail v) = v
                  | otherwise = map (* (-1)) v
        factor = div (firstTerm v) (firstTerm d)
        firstTerm = head . dropWhile (== 0) . tail

-- [.##.] (3) (1,3) (2) (2,3) (0,2) (0,1) {3,5,4,7}
--
-- [[3,0,0,0,0,1,1]
-- ,[5,0,1,0,0,0,1]
-- ,[4,0,0,1,1,1,0]
-- ,[7,1,1,0,1,0,0]
-- ]
--
-- [[7,1,1,0,1,0,0]
-- ,[5,0,1,0,0,0,1]
-- ,[4,0,0,1,1,1,0]
-- ,[3,0,0,0,0,1,1]
-- ]

gaussTransform :: (Num a, Eq a, Ord a, Integral a, Show a) => GaussMatrix [a] -> GaussMatrix [a]
gaussTransform gm = detractor:map detract rest
  where i = length $ takeWhile ((<= 1) . length . filter (/= 0)) $ tail $ transpose gm
        detractor = sidtrace "detractor :: " $ head $ filter ((/= 0) . head . drop i . tail) $ reverse $ sortOn (length . takeWhile (== 0) . tail) gm
        rest = filter (/= detractor) gm
        detract row | row !! (i + 1) == 0 = row
                    | otherwise = modify detractor row

-- This Gauss elimination algorithm will only work as long as all vectors only contain 0 or 1 (apart from the result vector)
gauss :: (Num a, Eq a, Ord a, Integral a, Show a) => GaussMatrix [a] -> GaussMatrix [a]
gauss gm | gaussSolved gm = gm
         | otherwise = gauss $ ftrace (showGrid " ") $ sortEchelon $ gaussTransform gm

type JoltageMatrix = GaussMatrix Joltages

joltageMatrix :: Machine -> JoltageMatrix
joltageMatrix m = sortEchelon $ transpose $ [ej] ++ map (buttonVector ej) (buttons m)
  where ej = expectedJoltages m

configureMachine :: Machine -> Int
configureMachine = sum . map head . ftrace (showGrid " ") . gauss . joltageMatrix

part2 :: Solver
part2 = show . sum . map (configureMachine . machine . words) . lines

tests :: Tests
tests =
  [ show . length . lines
  ]

