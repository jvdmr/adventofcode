{-# LANGUAGE FlexibleInstances, TypeSynonymInstances, FlexibleContexts, MultiParamTypeClasses #-}
module AoC2026.Day05
  ( part1
  , part2
  , tests
  ) where

import Prelude hiding (foldl) -- use foldl' instead of foldl

import Data.List (nub)

import AoC (Solver, Tests)
import AoC.Dijkstra (Distance(Infinity), dijkstraMax, GName (..), GGraph (..))

type DisplayNumber = String

data Button = Append Char
            | Multiply Int
            | Divide Int
            | Replace Char Char
            | Oct
            | Bksp
  deriving (Show, Eq)

type Buttons = [Button]

parseButton :: String -> Button
parseButton ['[', a, ']'] = Append a
parseButton ['[', '*', n, ']'] = Multiply $ read [n]
parseButton ['[', '/', n, ']'] = Divide $ read [n]
parseButton ['[', a, '-', '>', b, ']'] = Replace a b
parseButton "[oct]" = Oct
parseButton "[bksp]" = Bksp

parseButtons :: String -> Buttons
parseButtons = map parseButton . words

decimalToOctal :: Int -> String
decimalToOctal 0 = "0"
decimalToOctal n = decimalToOctal (n `div` 8) ++ show (n `mod` 8)

trim :: DisplayNumber -> DisplayNumber
trim "0" = "0"
trim ('0':rst) = rst
trim dn = dn

exec :: DisplayNumber -> Button -> DisplayNumber
exec "0" (Append a) = [a]
exec dn (Append a) = dn ++ [a]
exec dn (Multiply n) = show $ (read dn) * n
exec dn (Divide n) = show $ (read dn) `div` n
exec dn (Replace a b) = map atob dn
  where atob c | c == a = b
               | otherwise = c
exec dn Oct = trim $ decimalToOctal $ read dn
exec [c] Bksp = "0"
exec dn Bksp = init dn

combineButtons :: Int -> Buttons -> [Buttons]
combineButtons 0 _ = [[]]
combineButtons n buttons = nub $ buttons' ++ (concat $ map addButtons $ buttons')
  where addButtons = flip map buttons . flip (:)
        buttons' = combineButtons (n - 1) buttons

part1 :: Solver
part1 = show . sum . nub . map (read . foldl' exec "0") . combineButtons 3 . parseButtons . head . lines

-- <!-- Dijkstra stuff
instance GName DisplayNumber
instance GGraph Buttons DisplayNumber where
  nodes _ = map show [0..9999]
  edges buttons dn = map (flip (,) 1) $ filter ((<= 4) . length) $ map (exec dn) buttons
-- -->

findDisplayNumbers :: Buttons -> [DisplayNumber]
findDisplayNumbers buttons = filter possibleDisplayNumber $ nodes buttons
  where possibleDisplayNumber :: DisplayNumber -> Bool
        possibleDisplayNumber = dijkstraMax buttons "0" Infinity

part2 :: Solver
part2 = show . sum . map read . findDisplayNumbers . parseButtons . head . lines

tests :: Tests
tests =
  [ show . length . lines
  , show . parseButtons . head . lines
  -- , show . combineButtons 3 . parseButtons . head . lines
  , part1
  , part2
  ]

