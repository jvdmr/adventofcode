{-# LANGUAGE FlexibleInstances, TypeSynonymInstances, FlexibleContexts #-}
module AoC2026.Day04
  ( part1
  , part2
  , tests
  ) where

import Prelude hiding (foldl) -- use foldl' instead of foldl

import Data.List (intercalate)

import AoC (Solver, Tests)
import AoC.Text (paragraphs)
import AoC.Util (ignoreInput)

colors :: [String]
colors = map (:[]) "roygbv"

(=?=) :: Char -> Char -> Bool
(=?=) '?' _ = True
(=?=) _ '?' = True
(=?=) a b = a == b

match :: String -> String -> Bool
match str = all (uncurry (=?=)) . zip str

findPattern :: String -> String
findPattern str = head $ dropWhile (not . match str . concat . repeat) possibilities
  where possibilities = filter (match str) $ concat $ colors:map (flip map colors . (++)) possibilities

part1 :: Solver
part1 = show . sum . map (length . findPattern) . head . paragraphs

part2 :: Solver
part2 = show . length . findPattern . concat . head . paragraphs

tests :: Tests
tests =
  [ show . length . lines
  , show . sum . map (length . findPattern) . head . paragraphs
  , show . length . findPattern . concat . head . drop 1 . paragraphs
  ]

