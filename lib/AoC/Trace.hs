{-# LANGUAGE FlexibleInstances, TypeSynonymInstances, FlexibleContexts #-}
module AoC.Trace
  ( trace
  , idtrace
  , ftrace
  , rtrace
  , rtrace2
  , rftrace
  , rftrace2
  , showCGrid
  , showCGrids
  , showGrid
  , showGrids
  ) where

import Data.List (intercalate, transpose)
import Debug.Trace (trace)

showGrid :: Show a => [[a]] -> String
showGrid = (++) "\n" . flip (++) "\n" . intercalate "\n" . map (intercalate " " . map show)

showCGrid :: [[Char]] -> String
showCGrid = (++) "\n" . flip (++) "\n" . intercalate "\n"

showGrids :: Show a => [[[a]]] -> String
showGrids gs = showCGrid [intercalate "    " $ map show z | z <- transpose gs]

showCGrids :: [[[Char]]] -> String
showCGrids gs = showCGrid [intercalate "    " z | z <- transpose gs]

idtrace :: (Show a) => a -> a
idtrace x = trace (show x) x

ftrace :: (a -> String) -> a -> a
ftrace f x = trace (f x) x

rftrace :: (a -> String) -> (b -> String) -> (a -> b) -> a -> b
rftrace showa showb f n = ftrace (\r -> showa n ++ " -> " ++ showb r) $ f n

rftrace2 :: (a -> String) -> (b -> String) -> (c -> String) -> (a -> b -> c) -> a -> b -> c
rftrace2 showa showb showc f m n = ftrace (\r -> showa m ++ " -> " ++ showb n ++ " -> " ++ showc r) $ f m n

rtrace :: (Show a, Show b) => (a -> b) -> a -> b
rtrace = rftrace show show

rtrace2 :: (Show a, Show b, Show c) => (a -> b -> c) -> a -> b -> c
rtrace2 = rftrace2 show show show

