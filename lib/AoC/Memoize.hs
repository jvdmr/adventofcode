{-# LANGUAGE FlexibleInstances, TypeSynonymInstances, FlexibleContexts #-}
module AoC.Memoize
  ( MemoizableFunction (..)
  , MemoizedFunction (..)
  , memoize
  , fixMemo
  , fixMemo2
  , fib
  ) where

import Data.Function (fix)

type MemoizableFunction func = func -> func
type MemoizedFunction func = func

-- memoizes results by creating thunks for every possible result.
-- thunks are only evaluated once.
memoize :: (Int -> b) -> MemoizedFunction (Int -> b)
memoize f = (map f [0..] !!)

memoize2 :: (Int -> Int -> b) -> MemoizedFunction (Int -> Int -> b)
memoize2 f i j = [[f m n | m <- [0..]] | n <- [0..]] !! j !! i

-- takes recursion away so GHC can inline the function.
fixMemo :: MemoizableFunction (Int -> b) -> MemoizedFunction (Int -> b)
fixMemo mf = fix (memoize . mf)

fixMemo2 :: MemoizableFunction (Int -> Int -> b) -> MemoizedFunction (Int -> Int -> b)
fixMemo2 mf = fix (memoize2 . mf)

-- example
fib' :: MemoizableFunction (Int -> Integer)
fib' _ 0 = 0
fib' _ 1 = 1
fib' f x = f (x - 1) + f (x - 2)

fib :: MemoizedFunction (Int -> Integer)
fib = fixMemo fib'

