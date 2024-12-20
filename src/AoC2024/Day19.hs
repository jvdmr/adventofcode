{-# LANGUAGE FlexibleInstances, TypeSynonymInstances, FlexibleContexts #-}
module AoC2024.Day19
  ( part1
  , part2
  , tests
  ) where

import Data.List (foldl', sort, groupBy, intercalate)
import Data.List.Split (splitOn)
import Data.Either (rights, lefts)

import AoC (Solver, Tests)
import AoC.Util (equating, head', ($<), ($>))
import Text.Parsec.Char (string')
import AoC.Parsec
import AoC.Trace

-- groupTowels :: [String] -> [(Char, [String])]
-- groupTowels = zipped . groupBy (equating head') . reverse . sort
--   where zipped groupedTowels = zip (map (head . head) groupedTowels) (map (map tail) groupedTowels)

quote :: String -> String
quote s = "'" ++ s ++ "'"

expecting :: [String] -> String
expecting [s] = s
expecting ss = "one of " ++ intercalate "," (map quote ss)

-- matchTowelChar ::
--   Stream s m Char =>
--     Char ->
--       String -> ParsecT s u m String
-- matchTowelChar c s = char c >>= return . (:s)
--   <?> quote [c] ++ " after already matching " ++ quote (reverse s)

-- matchTowelRestStr ::
--   Stream s m Char =>
--     [(ParsecT s u m Char, Char -> ParsecT s u m [String])] ->
--       String ->
--         String -> ParsecT s u m [String]
-- matchTowelRestStr gtps prefix [] = matchTowels gtps >>= return . (prefix:)
-- matchTowelRestStr gtps prefix s = parserTraced ("Trying to match '" ++ reverse prefix ++ ":" ++ s ++ "'") (
--   (
--     foldl' (>>=) (char (head s) >>= return . (:reverse prefix)) $
--       map matchTowelChar $ reverse $ tail s
--       ) >>=
--         \t -> matchTowels gtps >>= return . (:) (reverse t)
--       )
--   <?> quote s ++ " after prefix " ++ quote prefix

-- matchTowelRest ::
--   Stream s m Char =>
--     [(ParsecT s u m Char, Char -> ParsecT s u m [String])] ->
--       [String] ->
--         Char -> ParsecT s u m [String]
-- matchTowelRest gtps ss c = (choice $ map (try . matchTowelRestStr gtps [c]) ss)
--   <?> expecting (map quote ss) ++ " after " ++ quote [c]

-- matchTowels ::
--   Stream s m Char =>
--     [(ParsecT s u m Char, Char -> ParsecT s u m [String])] ->
--       ParsecT s u m [String]
-- matchTowels tps = (foldr (<|>) (eof >> return []) $ map (try . uncurry (>>=)) tps)

-- design ::
--   Stream s m Char =>
--     [String] ->
--       ParsecT s u m [String]
-- design towels = (matchTowels groupedTowelParsers >>= return)
--   <?> expecting (map (show . fst) groupedTowels)
--   where groupedTowelParsers = map (($<) char . ($>) (matchTowelRest groupedTowelParsers)) groupedTowels
--         groupedTowels = groupTowels towels

-- retry

design ::
  Stream s m Char =>
    [String] ->
      ParsecT s u m [String]
design towels = parseTowels
  <?> expecting towels
  where parseTowels = parserTraced "" $ foldr (<|>) (eof >> return []) $ map (try . flip (>>) parseTowels . string') towels

parseTowels :: [[String]] -> [Either ParseError [String]]
parseTowels [[patternss], designss] = map (parse (design towels) "towels") designss
  where towels = splitOn ", " patternss

tests :: Tests
tests =
  [ show . length . lines
  ]

part1 :: Solver
part1 = show . length . sidtrace "matched: " . rights . (ftrace $ intercalate "\n" . map show . lefts) . parseTowels . splitOn [""] . lines

part2 :: Solver
part2 = ("Not yet solved! " ++) . show . length . lines

