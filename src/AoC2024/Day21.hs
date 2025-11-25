{-# LANGUAGE FlexibleInstances, TypeSynonymInstances, FlexibleContexts, TypeFamilies #-}
module AoC2024.Day21
  ( part1
  , part2
  , tests
  ) where

import Data.List (nub, groupBy, sort)
import qualified Data.Map as M (Map, fromList, (!), keys)

import AoC (Solver, Tests)
import AoC.Util (readChar, equating, shortestLists)
import AoC.Grid
import AoC.Bfs
import AoC.Trace

-- Actual path

data Move = Go Direction | Press
  deriving (Eq, Ord)

instance Show Move where
  show (Go d) = show d
  show Press = "A"

-- Numpad buttons / grid

class HasStartpoint a where
  startpoint :: a

data Numeric = FAIL | A | Button Int
  deriving (Eq, Show, Ord)

instance HasStartpoint Numeric where
  startpoint = A

numeric :: Char -> Numeric
numeric 'A' = A
numeric ' ' = FAIL
numeric d = Button $ readChar d

type NumericKeypad = Grid Numeric

numericKeypad :: NumericKeypad
numericKeypad = mapG numeric $ Grid
  [ "789", "456", "123", " 0A" ]

-- DPad buttons / grid

data Directional = BAD | Activate | DButton Direction
  deriving (Eq, Show, Ord)

instance HasStartpoint Directional where
  startpoint = Activate

directional :: Char -> Directional
directional 'A' = Activate
directional ' ' = BAD
directional d = DButton $ parseDirection d

fromMove :: Move -> Directional
fromMove Press = Activate
fromMove (Go d) = DButton d

type DirectionalKeypad = Grid Directional

directionalKeypad :: DirectionalKeypad
directionalKeypad = mapG directional $ Grid
  [ " ^A", "<v>" ]

-- Generic keypad functions

loc :: (Eq a) => Grid a -> a -> Coord Int
loc kp n = head $ filter ((==) n . (!) kp) $ coords kp

nbs :: (Eq a) => Grid a -> a -> (Move, a) -> [(Move, a)]
nbs kp avoid (d, n) = filter ((/=) avoid . snd) [(Go d', kp ! c') | d' <- dirs d, c' <- [go d' c], inGrid kp c']
  where c = loc kp n
        dirs Press = [L, D, U, R]
        dirs (Go dir) = nub (dir:[L, D, U, R])

keypadBfsPath :: (Eq a) => ((Move, a) -> [(Move, a)]) -> (Move, a) -> [([(Move, a)], Int)]
keypadBfsPath neighbors start = bfsAdvanced ignoreSeen (pathToAdv unseen neighbors) [start]
  where unseen as a = snd a `notElem` map snd as

groupPaths :: (Eq a, Ord a) => [(a, [Move])] -> [(a, [[Move]])]
groupPaths = map transformGroup . groupBy (equating fst) . sort
  where transformGroup ps = (fst $ head ps, shortestLists $ map snd ps)

type PathMap a = M.Map a (M.Map a [[Move]])

-- Paths

numericPaths :: PathMap Numeric
numericPaths = M.fromList [(a, M.fromList $ groupPaths [(snd $ head path, reverse $ init $ Press:map fst path) | path <- map fst $ keypadBfsPath nnbs (Press, a), not $ null path]) 
             | a <- nodes]
  where nodes = filter ((/=) FAIL) $ concat $ ungrid numericKeypad
        nnbs = nbs numericKeypad FAIL

directionalPaths :: PathMap Directional
directionalPaths = M.fromList [(a, M.fromList $ groupPaths [(snd $ head path, reverse $ init $ Press:map fst path) | path <- map fst $ keypadBfsPath dnbs (Press, a), not $ null path]) 
                 | a <- nodes]
  where nodes = filter ((/=) BAD) $ concat $ ungrid directionalKeypad
        dnbs = nbs directionalKeypad BAD

buttonSequence :: (Ord a, HasStartpoint a) => PathMap a -> [a] -> [[Move]]
buttonSequence pm ns = fst $ foldl' (uncurry path) ([[]], startpoint) ns
  where path prevs a b = ([prev ++ p | p <- pm M.! a M.! b, prev <- prevs], b)

nrobots :: [PathMap Numeric] -> Int -> PathMap Numeric
nrobots _ 0 = numericPaths
nrobots pms n = M.fromList [(a, M.fromList [(b, shortestLists $ concat $ map (buttonSequence directionalPaths . map fromMove) $ pms' M.! a M.! b) | b <- M.keys (pms' M.! a)]) | a <- M.keys pms']
  where pms' = pms !! (n - 1)

robotlst :: [PathMap Numeric]
robotlst = map (nrobots robotlst) [0..]

btns :: Int -> [Char] -> [[Move]]
btns n = buttonSequence (robotlst !! n) . map numeric

complexity :: Int -> [Char] -> Int
complexity n code = rtrace2 (*) (read $ init code) (length $ head $ shortestLists $ btns n code)

tests :: Tests
tests =
  [ show . length . lines
  , map (head . show) . head . btns 0 . head . lines
  , map (head . show) . head . btns 1 . head . lines
  , map (head . show) . head . btns 2 . head . lines
  , map (head . show) . head . btns 3 . head . lines
  , show . map (rtrace (head . btns 0)) . lines
  , show . map (rtrace (head . btns 1)) . lines
  , show . map (rtrace (head . btns 2)) . lines
  , show . map (rtrace (head . btns 3)) . lines
  , show . complexity 2 . head . lines
  , show . complexity 3 . head . lines
  , show . sum . map (complexity 2) . lines
  , show . sum . map (complexity 3) . lines
  , show . sum . map (complexity 4) . lines
  , show . sum . map (complexity 5) . lines
  ]

part1 :: Solver
part1 = show . sum . map (complexity 2) . lines

part2 :: Solver
part2 = show . sum . map (complexity 25) . lines

