{-# LANGUAGE FlexibleInstances, TypeSynonymInstances, FlexibleContexts #-}
module AoC2026.Day11
  ( part1
  , part2
  , tests
  ) where

import Prelude hiding (foldl) -- use foldl' instead of foldl

import Data.List (intercalate, sort)

import AoC (Solver, Tests)
import AoC.Parsec
  ( ParsecT (..)
  , Stream (..)
  , char
  , digit
  , many
  , many1
  , parse
  , newline
  , right
  , space
  , string
  , try
  , (<|>)
  , (<?>)
  )
import AoC.Util (uniq)

import AoC.Trace (rtrace2)

data Instr = Add Int
           | SubAcc Int
           | If Ordering Int Instr
  deriving (Show, Eq)

type Software = [Instr]

acc :: Stream s m Char => ParsecT s u m String
acc =     (string "acc")
      <?> "(acc)"

number :: Stream s m Char => ParsecT s u m Int
number =     (char '-' >> number >>= return . negate)
         <|> (many1 digit >>= return . read)
         <?> "(number)"

operator :: Stream s m Char => Char -> ParsecT s u m Char
operator o =     try (space >> char o >>= \c -> space >> return c)
             <?> "(operator '" ++ show o ++ "')"

comparator :: Stream s m Char => ParsecT s u m Ordering
comparator =     (operator '>' >> return GT)
             <|> (operator '<' >> return LT)
             <?> "(comparator)"

condition :: Stream s m Char => Instr -> ParsecT s u m Instr
condition bi =     (string " if " >> acc >> comparator >>= \c -> number >>= \n -> newline >> return (If c n bi))
               <|> (newline >> return bi)
               <?> "(condition after '" ++ show bi ++ "')"

instr :: Stream s m Char => ParsecT s u m Instr
instr =     (acc >> operator '+' >> number >>= condition . Add >>= return)
        <|> (number >>= \n -> operator '-' >> acc >> condition (SubAcc n) >>= return)
        <?> "(instr)"

software :: Stream s m Char => ParsecT s u m Software
software =     (many (acc >> operator '=' >> instr) >>= return)
           <?> "(software)"

apply :: Int -> Instr -> Int
apply accumulator (Add n) = accumulator + n
apply accumulator (SubAcc n) = n - accumulator
apply accumulator (If o n i) | compare accumulator n == o = apply accumulator i
                             | otherwise = accumulator

run :: Int -> Software -> Int
run accumulator [] = accumulator
run accumulator (instruction:rst) = run (apply accumulator instruction) rst

part1 :: Solver
part1 = show . run 2026 . right . parse software "(input)"

reverseIf :: Ordering -> Int -> Instr -> Int -> [Int]
reverseIf o v i n | compare n v == o = rr
                  | otherwise = n:rr
  where rr = filter ((==) o . flip compare v) $ reverseRun [n] i

-- reverseIf :: Instr -> Int -> [Int]
-- reverseIf (If o v (Add n)) r = undefined
-- reverseIf (If GT v (SubAcc n)) r = undefined 
-- reverseIf (If LT v (SubAcc n)) r = if n - (v-1) >= v then if r < v then [] else [r] else
--   where rr = filter ((==) o . flip compare v) $ reverseRun [n] i

reverseRun :: [Int] -> Instr -> [Int]
reverseRun ns (Add n) = map (flip (-) n) ns
reverseRun ns (SubAcc n) = map ((-) n) ns
reverseRun ns (If o n i) = uniq $ sort $ concat $ map (reverseIf o n i) ns

inputsFor :: Int -> Software -> [Int]
inputsFor n = foldl' (rtrace2 reverseRun) [n] . reverse

part2 :: Solver
part2 = show . length . inputsFor 2026 . right . parse software "(input)"

tests :: Tests
tests =
  [ show . length . lines
  , (++) "\n" . intercalate "\n" . map show . right . parse software "(input)"
  ]

