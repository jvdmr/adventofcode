{-# LANGUAGE FlexibleInstances, TypeSynonymInstances, FlexibleContexts #-}
module AoC2026.Day07
  ( part1
  , part2
  , tests
  ) where

import Prelude hiding (foldl) -- use foldl' instead of foldl

import Data.List.Split (splitOn)
import Data.Map (Map, fromList, (!))

import AoC (Solver, Tests)
import AoC.Grid (Coord (..), add)
import AoC.Pair (pair)

type Label = String

data Instruction = At Label Coord
                 | From Label Coord Label
                 | Between Label Label Label
  deriving (Show, Eq)

label :: Instruction -> Label
label (At l _) = l
label (From l _ _) = l
label (Between l _ _) = l

readRel :: String -> Int
readRel ('+':rst) = read rst
readRel ('-':rst) = (-1) * read rst

parseInstruction :: [String] -> Instruction
parseInstruction [l, "is", "at", xy] = At l (pair $ map read $ splitOn "," xy)
parseInstruction [l, "is", xy, "from", l2] = From l (pair $ map readRel $ splitOn "," xy) l2
parseInstruction [l, "is", "between", l2, "and", l3] = Between l l2 l3

type Instructions = Map Label Coord

middle :: Coord -> Coord -> Coord
middle (xa, ya) (xb, yb) = (div (xa + xb) 2, div (ya + yb) 2)

parseInstructions :: [[String]] -> Instructions
parseInstructions inss = instructions
  where instructions = fromList [(label ins, exec ins) | ins <- map parseInstruction inss]
        exec (At _ c) = c
        exec (From _ c l) = add c $ instructions ! l
        exec (Between _ a b) = middle (instructions ! a) (instructions ! b)

trimOutput :: String -> String
trimOutput = init . tail

part1 :: Solver
part1 = trimOutput . show . (! "SHOVEL") . parseInstructions . map words . lines

part2 :: Solver
part2 = ("Not yet solved!\n" ++) . show . length . lines

tests :: Tests
tests =
  [ show . length . lines
  ]

