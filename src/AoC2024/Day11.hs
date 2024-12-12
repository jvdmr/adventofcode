{-# LANGUAGE FlexibleInstances, TypeSynonymInstances, FlexibleContexts #-}
module AoC2024.Day11
  ( part1
  , part2
  , tests
  ) where

import Data.List.Split (chunksOf)

import AoC (Solver, Tests)
import AoC.Memoize
import AoC.Trace

halves :: String -> [Int]
halves s = map read $ chunksOf (length s `div` 2) s

blink :: Int -> [Int]
blink n | even $ length s = halves s
        | n == 0 = [1]
        | otherwise = [n * 2024]
  where s = show n

blinkLine :: [Int] -> [Int]
blinkLine = concat . map blink

blinkLine' :: [Int] -> [Int]
blinkLine' = idtrace . blinkLine

part1 :: Solver
part1 = show . length . flip (!!) 25 . iterate blinkLine . map read . words . head . lines

-- memoization

blinkM :: MemoizedFunction (Int -> [Int])
blinkM = memoize blink

blinkN :: MemoizableFunction (Int -> Int -> Int)
blinkN f 1 = length . blinkM
blinkN f i = sum . map (f (i - 1)) . blinkM

blinkLineN :: Int -> MemoizedFunction ([Int] -> [Int])
blinkLineN = map . fixMemo2 blinkN
-- blinkLineN = sum . map $ fixMemo2 blinkN

tests :: Tests
tests =
  [ show . length . flip (!!) 1 . iterate blinkLine . map read . words . head . lines
  , show . length . flip (!!) 6 . iterate blinkLine . map read . words . head . lines
  , show . length . flip (!!) 6 . iterate blinkLine' . map read . words . head . lines
  , show . blinkLineN 6 . map read . words . head . lines
  , show . blinkLineN 25 . map read . words . head . lines
  ]

part2 :: Solver
part2 = show . length . lines
-- part2 = show . memoize blinkLineMN 75 . (:[]) . head . map read . words . head . lines
-- part2 = show . memoize blinkLineMN 25 . map read . words . head . lines

