{-# LANGUAGE FlexibleInstances, TypeSynonymInstances, FlexibleContexts, NumericUnderscores #-}
module AoC2026.Day08
  ( part1
  , part2
  , tests
  ) where

import Prelude hiding (foldl) -- use foldl' instead of foldl

import AoC (Solver, Tests)

type Seed = String
type Start = Int
type Length = Int
data Password = Password Start Length Seed
  deriving (Show, Eq)

specs :: [String] -> Password
specs [seed, start, l] = Password (read start) (read l) seed

-- -- bruteforce:
-- password :: Int -> Password -> String
-- password step (Password start l seed) | length seed < start + l = password (step + 1) $ Password start l $ seed ++ (reverse $ take step $ drop (step - 1) seed)
--                                       | otherwise = take l $ drop (start - 1) seed

seedIndex :: String -> Int -> Char
seedIndex _ 0 = error "Using 1-based indexing here!"
seedIndex seed n | n <= length seed = seed !! (n - 1)
                 | otherwise = seedIndex seed $ start + remainder
  where start = ceiling $ (sqrt (1 + 8 * fromIntegral n') - 1) / 2
        remainder = start * (start + 1) `div` 2 - n'
        n' = n - l
        l = length seed

password :: Password -> String
password (Password start l seed) = map (seedIndex seed) [start..start+l-1]

part1 :: Solver
part1 = show . password . specs . map (last . words) . lines

update :: Password -> Password
update (Password start l seed) = Password (start + 100_000_000_000_000) l seed

part2 :: Solver
part2 = show . password . update . specs . map (last . words) . lines

tests :: Tests
tests =
  [ show . length . lines
  ]

