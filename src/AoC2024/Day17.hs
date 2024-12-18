{-# LANGUAGE FlexibleInstances, TypeSynonymInstances, FlexibleContexts #-}
module AoC2024.Day17
  ( part1
  , part2
  , tests
  ) where

import Prelude hiding (foldl)
import Data.List (intercalate)
import Data.List.Split (splitOn)
import Data.Either (fromRight, isRight)

import AoC (Solver, Tests)
import AoC.Util (readChar, intToBin, binToInt, Binary(..), Bit(..))
import AoC.Parsec
import AoC.Trace

data Register = A | B | C
  deriving (Eq, Ord, Enum, Show)

data Operand = Lit Int
             | Reg Register
             | Reserved
  deriving (Eq, Show)

data OpCode = Adv | Bxl | Bst | Jnz | Bxc | Out | Bdv | Cdv
  deriving (Eq, Enum, Show)

data Code = Instr OpCode Operand
  deriving (Eq, Show)

literal :: Stream s m Char => ParsecT s u m Operand
literal = (digit >>= return . Lit . readChar)

combo :: Stream s m Char => ParsecT s u m Operand
combo =     (oneOf "0123" >>= return . Lit . readChar)
        <|> (oneOf "456" >>= return . Reg . toEnum . flip (-) 4 . readChar)
        <|> (char '7' >> return Reserved)

code :: Stream s m Char => ParsecT s u m Code
code =     (char '0' >> combo >>= return . Instr Adv)
       <|> (char '1' >> literal >>= return . Instr Bxl)
       <|> (char '2' >> combo >>= return . Instr Bst)
       <|> (char '3' >> literal >>= return . Instr Jnz)
       <|> (char '4' >> literal >>= return . Instr Bxc)
       <|> (char '5' >> combo >>= return . Instr Out)
       <|> (char '6' >> combo >>= return . Instr Bdv)
       <|> (char '7' >> combo >>= return . Instr Cdv)
       <?> "code"

(!) :: Registers -> Register -> Int
(!) rs r = rs !! fromEnum r

write :: Register -> Int -> Registers -> Registers
write r v rs = map (\i -> if i == r then v else rs ! i) $ enumFrom A

type Registers = [Int]
data Program = Program Registers [Code]
  deriving (Eq, Show)

parseCode :: [Char] -> [Code]
parseCode = right . parse (many code) "program"

program :: [String] -> (Program, Output)
program input = (Program parsedRegisters parsedCode, map readChar rawCode)
  where parsedRegisters = map (read . last . splitOn ": ") registersS
        parsedCode = parseCode rawCode
        rawCode = map head $ splitOn "," $ last $ splitOn ": " programS
        [registersS, [programS]] = splitOn [""] input

type InsPointer = Int
type Output = [Int]
type ProgramState = (Registers, [Code], InsPointer, Output)

xorbits :: [Bit] -> [Bit] -> [Bit]
xorbits [] bs = []
xorbits as [] = []
xorbits (a:as) (b:bs) | a == b = Zero:xorbits as bs
                      | otherwise = One:xorbits as bs

bxor :: Binary -> Binary -> Binary
bxor (Binary as) (Binary bs) = Binary $ xorbits as' bs'
  where las = length as
        lbs = length bs
        as' = if las < lbs then (take (lbs - las) $ repeat Zero) ++ as else as
        bs' = if lbs < las then (take (las - lbs) $ repeat Zero) ++ bs else bs

xor :: Int -> Int -> Int
xor a b = binToInt $ bxor (intToBin a) (intToBin b)

type ExeF = ProgramState -> OpCode -> Operand -> ProgramState

val :: Registers -> Operand -> Int
val _ (Lit n) = n
val rs (Reg r) = rs ! r
val _ _ = 0

exe :: ExeF
exe (rs, instrs, ip, out) Adv op = let v = val rs op in (write A (rs ! A `div` 2^v) rs, instrs, ip + 1, out)
exe (rs, instrs, ip, out) Bxl (Lit v) = (write B (xor (rs ! B) v) rs, instrs, ip + 1, out)
exe (rs, instrs, ip, out) Bst op = let v = val rs op in (write B (mod v 8) rs, instrs, ip + 1, out)
exe (rs, instrs, ip, out) Jnz (Lit v) = (rs, instrs, if rs ! A == 0 then ip + 1 else v, out)
exe (rs, instrs, ip, out) Bxc _ = (write B (xor (rs ! B) (rs ! C)) rs, instrs, ip + 1, out)
exe (rs, instrs, ip, out) Out op = let v = val rs op in (rs, instrs, ip + 1, (mod v 8):out)
exe (rs, instrs, ip, out) Bdv op = let v = val rs op in (write B (rs ! A `div` 2^v) rs, instrs, ip + 1, out)
exe (rs, instrs, ip, out) Cdv op = let v = val rs op in (write C (rs ! A `div` 2^v) rs, instrs, ip + 1, out)

execute :: ExeF -> ProgramState -> ProgramState
execute exef (rs, instrs, ip, out) | ip < length instrs = execute exef $ exef (rs, instrs, ip, out) c v
                                   | otherwise = (rs, instrs, ip, out)
  where (Instr c v) = instrs !! ip

run :: Program -> ProgramState
run (Program rs ops) = execute exe (rs, ops, 0, [])

registers :: ProgramState -> Registers
registers (rs, _, _, _) = rs

output :: ProgramState -> String
output (_, _, _, out) = intercalate "," $ map show $ reverse out

emptyRegisters :: Registers
emptyRegisters = map fst $ zip [0..] $ enumFrom A

tests :: Tests
tests =
  [ show . fst . program . lines
  , const $ show $ registers $ run $ Program (write C 9 emptyRegisters) $ parseCode "26"
  , const $ output $ run $ Program (write A 10 emptyRegisters) $ parseCode "505154"
  , const $ output $ sftrace registers $ run $ Program (write A 2024 emptyRegisters) $ parseCode "015430"
  , const $ show $ registers $ run $ Program (write B 29 emptyRegisters) $ parseCode "17"
  , const $ show $ registers $ run $ Program (write C 43690 $ write B 2024 emptyRegisters) $ parseCode "40"
  ]

part1 :: Solver
part1 = output . run . fst . program . lines

exe' :: ExeF
exe' (rs, instrs, ip, out) Adv op = let v = val rs op in (write A ((rs ! A) * (2^v)) rs, instrs, ip + 1, out)
exe' (rs, instrs, ip, out) Bxl (Lit v) = (write B (xor (rs ! B) v) rs, instrs, ip + 1, out)
exe' (rs, instrs, ip, out) Bst (Reg r) = (write r (rs ! B) rs, instrs, ip + 1, out)
exe' (rs, instrs, ip, out) Bst (Lit _) = (rs, instrs, ip + 1, out)
exe' (rs, instrs, ip, out) Jnz (Lit v) = (write A 0 rs, instrs, ip + 1, out)
exe' (rs, instrs, ip, (o:out)) Out (Reg r) = (write r o rs, instrs, ip + 1, tail out)
exe' (rs, instrs, ip, out) Out (Lit _) = (rs, instrs, ip + 1, tail out)

-- exe' (rs, instrs, ip, out) Bxc _ = (write B (xor (rs ! B) (rs ! C)) rs, instrs, ip + 1, out)
-- exe' (rs, instrs, ip, out) Bdv op = let v = val rs op in (write B (rs ! A `div` 2^v) rs, instrs, ip + 1, out)
-- exe' (rs, instrs, ip, out) Cdv op = let v = val rs op in (write C (rs ! A `div` 2^v) rs, instrs, ip + 1, out)

run' :: (Program, Output) -> ProgramState
run' (Program rs ops, orig) = execute exe' (rs, reverse ops, 0, orig)

part2 :: Solver
part2 = output . run . fst . program . lines
-- part2 = show . head . flip filter [0..] . rtrace . f . program . lines
--   where f (Program rs ops) a =
--           let ops' = parse (many code) "find fixpoint" $ filter ((/=) ',') $ output $ run $ Program (write A a rs) ops
--               in isRight ops' && ops == fromRight [] ops'

