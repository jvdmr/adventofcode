{-# LANGUAGE FlexibleInstances, TypeSynonymInstances, FlexibleContexts, MultiParamTypeClasses #-}

module AoC.Dijkstra
  ( dijkstra
  , dijkstraMax
  , dijkstraPaths
  , aStar
  , GName (..)
  , GGraph (..)
  , Distance (..)
  , fromDistance
  ) where

import Data.List (sortOn)
import Data.Map ((!))
import qualified Data.Map as M

-- <!-- Dijkstra stuff
-- instance GName SomeType
-- instance GGraph SomeOtherType SomeType where
--   nodes _ = list of nodes
--   edges buttons dn = list of pairs (nodename, distance)
-- -->

-- Define according to your node's id - coordinates, labels, ...
class (Show a, Eq a, Ord a) => GName a

-- Define according to your graph's structure
-- n is probably the same as GName
class GName n => GGraph g n where
  -- get a list of all nodes
  nodes :: GName n => g -> [n]
  -- get a list of a node's neighbors and the distance to them
  edges :: GName n => g -> n -> [(n, Distance)]

data Distance = Dist Int
              | Infinity
              deriving (Eq, Show)

instance Ord Distance where
  compare Infinity Infinity = EQ
  compare Infinity _ = GT
  compare _ Infinity = LT
  compare (Dist a) (Dist b) = compare a b

instance Num Distance where
  negate (Dist a) = Dist $ negate a
  negate Infinity = Infinity
  (+) Infinity _ = Infinity
  (+) _ Infinity = Infinity
  (+) (Dist a) (Dist b) = Dist $ a + b
  (*) (Dist 0) _ = Dist 0
  (*) _ (Dist 0) = Dist 0
  (*) Infinity _ = Infinity
  (*) _ Infinity = Infinity
  (*) (Dist a) (Dist b) = Dist $ a * b
  fromInteger a = Dist $ fromInteger a
  abs Infinity = Infinity
  abs (Dist a) = Dist $ abs a
  signum Infinity = 1
  signum (Dist a) = Dist $ signum a

fromDistance :: Distance -> Int
fromDistance Infinity = error "Cannot convert Infinity to Integral"
fromDistance (Dist n) = n

type DGraph k a = M.Map k a
type Explored gname = M.Map gname Bool
type Queue gname = [(gname, Distance)]
type Node gname = [(gname, Distance)]

-- Helper function that performs the actual Dijkstra algorithm on prepared data.
dijkstraHelper :: GName k => (Queue k -> Queue k) -> DGraph k (Node k) -> Explored k -> Queue k -> Node k
dijkstraHelper _ _ _ [] = []
dijkstraHelper sortQueue g e ((n, d):q) = (n, d):dijkstraHelper sortQueue g e' (sortQueue $ filter unseen (q ++ nxt))
  where nxt = map totalDistance $ g ! n
        totalDistance (nn, nd) = (nn, nd + d)
        unseen (nn, _) = not $ M.findWithDefault False nn e'
        e' = M.insert n True e

-- Standard Dijkstra function that, provided with a graph with predefined
-- functions to find nodes and edges, and a starting node, returns a function
-- that will give the shortest distance from that node to another node in the
-- graph.
dijkstra :: (GName n, GGraph g n) => g -> n -> (n -> Distance)
dijkstra graph start = flip (M.findWithDefault Infinity) $ M.fromList $ dijkstraHelper (sortOn snd) nodified M.empty [(start, 0)]
  where nodified = M.fromList $ map nodify $ nodes graph
        nodify n = (n, edges graph n)

-- A* function
aStar :: (GName n, GGraph g n) => (Queue n -> Queue n) -> g -> n -> (n -> Distance)
aStar sortQueue graph start = flip (M.findWithDefault Infinity) $ M.fromList $ dijkstraHelper sortQueue nodified M.empty [(start, 0)]
  where nodified = M.fromList $ map nodify $ nodes graph
        nodify n = (n, edges graph n)

-- Modified Dijkstra function that will only tell you if node b is reachable from node a within a certain distance.
-- Can be used to find (un)reachable nodes by specifying distance Infinity.
dijkstraMax :: (GName n, GGraph g n) => g -> n -> Distance -> (n -> Bool)
dijkstraMax graph start Infinity = fix . dijkstra graph start
  where fix Infinity = False
        fix _ = True
dijkstraMax graph start maxd = flip (M.findWithDefault False) $ M.fromList $ map (flip (,) True . fst) $ takeWhile ((<= maxd) . snd) $ dijkstraHelper (sortOn snd) nodified M.empty [(start, 0)]
  where nodified = M.fromList $ map nodify $ nodes graph
        nodify n = (n, edges graph n)

-- Finds all nodes in a bidirectional graph on any path between s and e with the same length as the shortest path
dijkstraPaths :: (GName n, GGraph g n) => g -> n -> n -> [n]
dijkstraPaths graph a b | dist == Infinity = []
                        | dist == db a = filter pathNode $ nodes graph
                        | otherwise = error "Graph is not bidirectional"
  where da = dijkstra graph a
        db = dijkstra graph b
        dist = da b
        pathNode n = da n + db n == dist

