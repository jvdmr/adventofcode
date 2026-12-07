{-# LANGUAGE FlexibleInstances, TypeSynonymInstances, FlexibleContexts #-}
module AoC2026.Day06
  ( part1
  , part2
  , tests
  ) where

import Prelude hiding (foldl) -- use foldl' instead of foldl

import Data.List (nub)
import Data.List.Split (splitOn)
import Data.Map ((!))
import qualified Data.Map as M (Map, empty, fromList, keys, unionWith)

import AoC (Solver, Tests)
import AoC.Grid (Grid (..), Coord (..), add, coordsWhere, flipX, flipY, inGrid, maxCoord, neg, rotate, transpose)
import qualified AoC.Grid as G ((!))
import AoC.Pair (pair)
import AoC.Util (takeUntil)

type Light = Int
type Lights = M.Map Light [Light]
type AirField = Grid Light
type Orientation = M.Map Light Coord
type Origin = Coord

addLights :: Light -> [Light] -> (Lights, Orientation) -> (Lights, Orientation)
addLights a bs (lights, orientation) = (M.unionWith (curry $ nub . uncurry (++)) newLights lights, orientation)
  where newLights = M.fromList $ [(a, bs)] ++ [(b, [a]) | b <- bs]

parseOrientation :: String -> String -> (Light, Coord)
parseOrientation light coord = (read light, (read x, read y))
  where [x, y] = splitOn "," coord

parseOrientations :: [String] -> Orientation
parseOrientations orientations = M.fromList [uncurry parseOrientation $ pair $ splitOn "=" line | line <- orientations]

parseLights :: [[String]] -> (Lights, Orientation)
parseLights [[], orientations] = (M.empty, parseOrientations orientations)
parseLights [(conns:rst), orientations] = addLights (read a) bs $ parseLights [rst, orientations]
  where [a, bscsv] = splitOn "-" conns
        bs = map read $ splitOn "," bscsv

isCorner :: Lights -> Light -> Bool
isCorner lights n = (== 2) $ length $ lights ! n

findCorners :: Lights -> [Light]
findCorners lights = filter (isCorner lights) $ M.keys lights

isEdgeNode :: Lights -> Light -> Bool
isEdgeNode lights n = (<= 3) $ length $ lights ! n

findEdgeNeighbors :: Lights -> Light -> [Light]
findEdgeNeighbors lights n = filter (isEdgeNode lights) $ lights ! n

(*!*) :: AirField -> Coord -> Light
(*!*) airField coord = airField G.! coord

-- top or left edge of the grid
tlEdgeNode :: Lights -> AirField -> Coord -> Light
tlEdgeNode lights airField (x, 0) = head $ filter ((/=) $ airField *!* (x - 2, 0)) $ findEdgeNeighbors lights $ airField *!* (x - 1, 0)
tlEdgeNode lights airField (0, y) = head $ filter ((/=) $ airField *!* (0, y - 2)) $ findEdgeNeighbors lights $ airField *!* (0, y - 1)

node :: Lights -> AirField -> Coord -> Light
node lights airField (x, y) = head $ filter ((/=) $ airField *!* (x - 1, y - 1)) commons
  where commons = filter (flip elem lNeighbors) tNeighbors
        lNeighbors = lights ! (airField *!* (x - 1, y))
        tNeighbors = lights ! (airField *!* (x, y - 1))

makeGrid :: (Lights, Orientation) -> (AirField, Orientation)
makeGrid (lights, orientation) = (airField, orientation)
  where firstCorner = head $ findCorners lights
        [rightNb, downNb] = findEdgeNeighbors lights firstCorner
        isEnd n | isCorner lights n = isCorner lights
                | otherwise = isEdgeNode lights
        otherLines = [let e = (tlEdgeNode lights airField (0, y)) in (e:takeUntil (isEnd e) [node lights airField (x, y) | x <- [1..]]) | y <- [2..]]
        rest = takeUntil (isCorner lights . head) otherLines
        airField = SGrid "\t" $
          [[firstCorner, rightNb] ++ takeUntil (isCorner lights) [tlEdgeNode lights airField (x, 0) | x <- [2..]]] ++
            [[downNb] ++ takeUntil (isEdgeNode lights) [node lights airField (x, 1) | x <- [1..]]] ++
              rest

findCenter :: AirField -> Light
findCenter airField = airField *!* (div mx 2, div my 2)
  where (mx, my) = maxCoord airField

part1 :: Solver
part1 = show . findCenter . fst . makeGrid . parseLights . splitOn [""] . lines

findCoord :: Light -> AirField -> Origin -> Coord
findCoord light airField origin = add origin $ head $ coordsWhere (== light) airField

correctOrientation :: Orientation -> AirField -> Bool
correctOrientation orientation airField = c2' == rc2' && c3' == rc3'
  where c1 = orientation ! 1
        c2' = add (neg c1) $ orientation ! 2
        c3' = add (neg c1) $ orientation ! 3
        rc1 = findCoord 1 airField (0, 0)
        rc2 = findCoord 2 airField (0, 0)
        rc3 = findCoord 3 airField (0, 0)
        rc2' = add (neg rc1) rc2
        rc3' = add (neg rc1) rc3

reposition :: Origin -> (AirField, Orientation) -> (AirField, Origin)
reposition origin (airField, orientation) | incorrectOrientation = reposition origin (orientedAirField, orientation)
                                          | incorrectOrigin = reposition movedOrigin (airField, orientation)
                                          | otherwise = (airField, origin)
  where checkPosition n = n == airField *!* (add (neg origin) $ orientation ! n)
        incorrectOrientation = not $ correctOrientation orientation airField
        orientedAirField = head $ filter (correctOrientation orientation) transformedAirFields
        incorrectOrigin = any (not . inGrid airField . add (neg origin) . (!) orientation) (M.keys orientation) || any (not . checkPosition) (M.keys orientation)
        movedOrigin = add (orientation ! 1) $ neg $ findCoord 1 airField origin
        transformedAirFields = [op airField | op <- [transpose, rotate, flipX, rotate . rotate, transpose . flipX, rotate . rotate . rotate, flipY]]

trimOutput :: String -> String
trimOutput = init . tail

part2 :: Solver
part2 = trimOutput . show . uncurry (findCoord 2026) . reposition (0, 0) . makeGrid . parseLights . splitOn [""] . lines

tests :: Tests
tests =
  [ show . length . lines
  -- debug part 2
  , trimOutput . show . uncurry (findCoord 7) . reposition (0, 0) . makeGrid . parseLights . splitOn [""] . lines
  ]

