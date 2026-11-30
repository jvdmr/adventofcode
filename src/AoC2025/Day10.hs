{-# LANGUAGE FlexibleInstances, TypeSynonymInstances, FlexibleContexts #-}
module AoC2025.Day10
  ( part1
  , part2
  , tests
  ) where

import Prelude hiding (foldl) -- use foldl' instead of foldl
import Data.List (sortOn)

import AoC (Solver, Tests)
import AoC.Bfs (bfs, NeighborFunction)
import AoC.Text (csl)
import AoC.Util (sublists, andF, groupOn, ignoreComments, ignoreInput)

import AoC.Util (tuple2F, tupleF)
import AoC.Trace (ftrace, tuple2ftrace, rftrace)

type BlinkenLights = [Bool]
type Button = [Int]
type EButton = ([Int], Int)
type Buttons = [Button]
type Joltages = [Int]

data Machine = Machine
  { expectedState::BlinkenLights
  , state::BlinkenLights
  , buttons::Buttons
  , buttonCombinations::[EButton]
  , buttonsPressed::Int
  , buttonAmplifier::Int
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

expandButton :: Int -> Button -> EButton
expandButton n b = (map affected $ take n [0..], 1)
  where affected i | elem i b = 1
                   | otherwise = 0

mergeExpandedButtons :: Int -> [EButton] -> EButton
mergeExpandedButtons n bs = (foldl' (zipWith (+)) (take n $ repeat 0) $ map fst bs, sum $ map snd bs)

keepBestButtons :: [EButton] -> [EButton]
keepBestButtons = map (head . sortOn snd) . groupOn fst . sortOn fst

machine :: [String] -> Machine
machine machineDesc = Machine
  { expectedState = es
  , state = take (length es) $ repeat False
  , buttons = bs
  , buttonCombinations = keepBestButtons $ map (mergeExpandedButtons (length js)) $ sublists $ map (expandButton $ length js) bs
  , buttonsPressed = 0
  , buttonAmplifier = 1
  , expectedJoltages = js
  }
  where es = parseBlinkenLights $ head machineDesc  -- expected state
        js = parseJoltages $ last machineDesc
        bs = parseButtons $ init $ tail machineDesc

type NextStatesFunction = NeighborFunction Machine

flipLight :: BlinkenLights -> Int -> BlinkenLights
flipLight (l:ls) 0 = (not l):ls
flipLight (l:ls) n = l:flipLight ls (n - 1)

pressLightsButton :: Machine -> Button -> Machine
pressLightsButton m b = m { state = (foldl' flipLight (state m) b) }

started :: Machine -> Bool
started m = state m == expectedState m

nextLightStates :: NextStatesFunction
nextLightStates machine = map (pressLightsButton machine) $ buttons machine

startMachine :: Machine -> Int
startMachine = snd . head . dropWhile (not . started . fst) . bfs nextLightStates

part1 :: Solver
part1 = show . sum . map (startMachine . machine . words) . ignoreComments . lines

-- Part 2

pressJoltagesButtons :: Machine -> EButton -> Machine
pressJoltagesButtons m (bs, bn) = m { expectedJoltages = zipWith (-) (expectedJoltages m) bs, buttonsPressed = buttonsPressed m + bn * buttonAmplifier m }

valid :: Machine -> Bool
valid = all (>= 0) . expectedJoltages

configured :: Machine -> Bool
configured = all even . expectedJoltages

ready :: Machine -> Bool
ready = all (== 0) . expectedJoltages

configureMachine :: Machine -> [Int]
configureMachine machine | ready machine = [buttonsPressed machine]
                         | configured machine = nextConfig $ ftrace (show . expectedJoltages) machine
                         | null newMachines = ftrace ((++) (show $ expectedJoltages machine) . (++) " -> " . show) []
                         | otherwise = concat $ map nextConfig newMachines
  where newMachines = map (tuple2ftrace (show . expectedJoltages) show (show . expectedJoltages)) $ filter (flip andF [valid, configured] . snd) $ map (tuple2F pressJoltagesButtons machine) $ buttonCombinations machine
--   where newMachines = filter (flip andF [valid, configured]) $ map (tuple2ftrace (show . expectedJoltages) show (\m -> show (expectedJoltages m) ++ if (andF m [valid, configured]) then " <<< !!!" else "")) $ map (tuple2F pressJoltagesButtons machine) $ buttonCombinations machine
--   where newMachines = filter (flip andF [configured, valid]) $ map (pressJoltagesButtons machine) $ buttonCombinations machine
        nextConfig machine' = configureMachine $ machine' { expectedJoltages = map (flip div 2) $ expectedJoltages machine', buttonAmplifier = 2 * buttonAmplifier machine' }

part2 :: Solver
part2 = show . sum . map (minimum . configureMachine . machine . words) . ignoreComments . lines

tests :: Tests
tests =
  [ show . length . lines
  , show . length . ignoreComments . lines
  , ignoreInput $ show $ length $ sublists [0, 1, 2, 3, 4, 5, 6, 7, 8]
  , ignoreInput $ show $ length $ sublists [0, 1, 2]
  , ignoreInput $ show $ sublists [0, 1, 2]
  , show . map (configureMachine . machine . words) . ignoreComments . lines
  ]

