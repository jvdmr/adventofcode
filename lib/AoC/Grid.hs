{-# LANGUAGE FlexibleInstances, TypeSynonymInstances, FlexibleContexts #-}
module AoC.Grid
  ( (!)
  , Axis (..)
  , ACoord (..)
  , Coord (..)
  , Direction (..)
  , Grid (..)
  , InOrOut (..)
  , add
  , backwards
  , border
  , cget
  , clockwise
  , combine
  , combine3
  , coords
  , coordsG
  , coordsWhere
  , coordsWhere'
  , countIOO
  , counterclockwise
  , diagonal
  , distance
  , drawCoords
  , drawGrid
  , drawSGrid
  , dropCol
  , dropRow
  , flipX
  , flipY
  , fromCoords
  , go
  , inGrid
  , inorout
  , insert
  , insertAt
  , insertAtRange
  , inside
  , isIn
  , isOut
  , mapCoords
  , mapSomeCoords
  , mapG
  , maxCoord
  , multiply
  , neg
  , noborder
  , outside
  , parseDirection
  , rotate
  , setData
  , size
  , surround
  , takeCol
  , takeRow
  , toGrid
  , toSGrid
  , transpose
  , ungrid
  ) where

import Data.List (sortOn, scanl')
import qualified Data.List as L (transpose)

import AoC.Pair (combine, combine3, add, neg, multiply, Pair (..))
import AoC.Util (between)
import qualified AoC.Trace as T (showGrid, showCGrid, showSGrid)

data Axis = X | Y
  deriving (Show, Eq)

type ACoord a = Pair a
type Coord = ACoord Int

-- Get part of a coordinate by specified axis
cget :: Axis -> ACoord a -> a
cget X (x, _) = x
cget Y (_, y) = y

-- calculate distance between two coordinates
distance :: Floating a => ACoord a -> ACoord a -> a
distance (a, b) (c, d) = sqrt $ x^2 + y^2
  where x = abs (a - c)
        y = abs (b - d)

data Grid a = Grid [[a]]
            | SGrid String [[a]]
  deriving (Eq)

toGrid :: Grid a -> Grid a
toGrid = Grid . ungrid

toSGrid :: String -> Grid a -> Grid a
toSGrid s = SGrid s . ungrid

setData :: Grid a -> [[b]] -> Grid b
setData (Grid _) a = Grid a
setData (SGrid s _) a = SGrid s a

ungrid :: Grid a -> [[a]]
ungrid (Grid a) = a
ungrid (SGrid _ a) = a

-- TODO check if replacable by show
drawGrid :: Grid Char -> String
drawGrid = T.showCGrid . ungrid

-- TODO check if replacable by show
drawSGrid :: String -> Grid String -> String
drawSGrid s = T.showSGrid s . ungrid

instance (Show a, Eq a) => Show (Grid a) where
  show (Grid a) | (head $ show $ head $ head a) == '\'' = T.showGrid "" $ map (:[]) a
                | otherwise = T.showGrid "" a
  show (SGrid s a) | (head $ show $ head $ head a) == '\'' = T.showGrid s $ map (:[]) a
                   | otherwise = T.showGrid s a

(!) :: Integral b => Grid a -> ACoord b -> a
(!) (Grid a) (x, y) = (a !! fromIntegral y) !! fromIntegral x
(!) (SGrid _ a) (x, y) = (a !! fromIntegral y) !! fromIntegral x

size :: (Num b) => Grid a -> ACoord b
size (Grid g) = (mx, my)
  where my = fromIntegral $ length g
        mx = fromIntegral $ length $ head g
size (SGrid _ g) = size $ Grid g

maxCoord :: Num b => Grid a -> ACoord b
maxCoord = add (-1, -1) . size

coords :: (Enum b, Num b) => Grid a -> [ACoord b]
coords g = [(x, y) | x <- [0..mx], y <- [0..my]] 
  where (mx, my) = maxCoord g

coordsWhere :: (Integral b, Enum b, Num b) => (a -> Bool) -> Grid a -> [ACoord b]
coordsWhere f g = coordsWhere' (f . (!) g) g

coordsWhere' :: (Integral b, Enum b, Num b) => (ACoord b -> Bool) -> Grid a -> [ACoord b]
coordsWhere' f g = filter f $ coords g

coordsG :: (Enum b, Num b) => Grid a -> Grid (ACoord b)
coordsG g = setData g [[(x, y) | x <- [0..mx]] | y <- [0..my]] 
  where (mx, my) = maxCoord g

mapG :: (a -> b) -> Grid a -> Grid b
mapG f g = setData g $ map (map f) $ ungrid g

mapCoords :: (Enum c, Num c) => (ACoord c -> b) -> Grid a -> Grid b
mapCoords f g = mapG f $ coordsG g

mapSomeCoords :: (Enum c, Num c, Eq c, Integral c) => (ACoord c -> a) -> Grid a -> [ACoord c] -> Grid a
mapSomeCoords f g cs = mapCoords f' g
  where f' c | elem c cs = f c
             | otherwise = g ! c

inGrid :: (Ord b, Num b) => Grid a -> ACoord b -> Bool
inGrid g (x, y) = between 0 mx x && between 0 my y
  where (mx, my) = maxCoord g

data Direction = U | R | D | L
  deriving (Eq, Ord, Read, Enum)

instance Show Direction where
  show U = "^"
  show R = ">"
  show D = "v"
  show L = "<"

parseDirection :: Char -> Direction
parseDirection '^' = U
parseDirection '>' = R
parseDirection 'v' = D
parseDirection '<' = L

clockwise :: Direction -> Direction
clockwise L = U
clockwise d = succ d

counterclockwise :: Direction -> Direction
counterclockwise U = L
counterclockwise d = pred d

backwards :: Direction -> Direction
backwards = clockwise . clockwise

go :: Num a => Direction -> ACoord a -> ACoord a
go D c = add c (0, 1)
go R c = add c (1, 0)
go U c = add c (0, -1)
go L c = add c (-1, 0)

surround :: (Show a, Num a) => ACoord a -> [ACoord a]
surround c = scanl' (flip go) (go U $ go R c) [D, D, L, L, U, U, R]

fromCoords :: (Ord a, Enum a) => [ACoord a] -> Grid (ACoord a)
fromCoords cs = Grid [[(x, y) | x <- [minX..maxX]] | y <- [minY..maxY]]
  where minX = minimum $ map fst cs
        minY = minimum $ map snd cs
        maxX = maximum $ map fst cs
        maxY = maximum $ map snd cs

drawCoords :: (Eq b, Ord b, Enum b) => a -> a -> [ACoord b] -> Grid a
drawCoords yes no cs = mapG draw $ fromCoords cs
  where draw c | elem c cs = yes
               | otherwise = no

border :: a -> Grid a -> Grid a
border a g = setData g ([y'] ++ g' ++ [y'])
  where g' = map (([a] ++) . (++ [a])) $ ungrid g
        lx' = length $ head g'
        y' = take lx' $ repeat a

noborder :: Grid a -> Grid a
noborder g = setData g (map (init . tail) $ init $ tail $ ungrid g)

data InOrOut = I | O
  deriving (Eq)

instance Show InOrOut where
  show I = "I"
  show O = " "

inorout :: (Enum b, Eq b, Num b) => [ACoord b] -> Grid a -> Grid InOrOut
inorout outC g = mapG ioo $ coordsG g
  where ioo c | elem c outC = O
              | otherwise = I

countIOO :: InOrOut -> Grid InOrOut -> Int
countIOO x g = length $ filter (== x) $ concat $ ungrid g

isIn :: Integral a => Grid InOrOut -> ACoord a -> Bool
isIn g c = (g ! c) == I

isOut :: Integral a => Grid InOrOut -> ACoord a -> Bool
isOut g c = (g ! c) == O

-- draw the inside and outside edges of a closed loop of coordinates
-- note: this function does not decide which is inside or outside
contours :: (Show a, Eq a, Num a) => [ACoord a] -> ([ACoord a], [ACoord a])
contours loop = (concat $ map fst splitSurroundings, concat $ map snd splitSurroundings)
  where splitInOut prv cur nxt = let s = tail $ dropWhile (/= nxt) $ inflst $ surround cur in (filter (flip notElem loop) $ takeWhile (/= prv) s, filter (flip notElem loop) $ takeWhile (/= nxt) $ tail $ dropWhile (/= prv) s)
        inflst l = l ++ inflst l
        splitSurroundings = followLine loop
        followLine [prv, cur] = take 2 $ followLine $ [prv, cur] ++ take 2 loop
        followLine (prv:cur:nxt:rst) = (splitInOut prv cur nxt):followLine (cur:nxt:rst)

outside :: (Show a, Eq a, Num a) => [ACoord a] -> [ACoord a]
outside loop = last $ sortOn length [cl, cr]
  where (cl, cr) = contours loop

inside :: (Show a, Eq a, Num a) => [ACoord a] -> [ACoord a]
inside loop = head $ sortOn length [cl, cr]
  where (cl, cr) = contours loop

insert :: Grid a -> a -> Coord -> Grid a
insert g@(Grid _) v c = insertAtRange g v c c
insert g@(SGrid s _) v c = insertAtRange g v c c

insertAt :: Grid a -> a -> [Coord] -> Grid a
insertAt g v cs = foldl' fv g cs
  where fv gr c = insertAtRange gr v c c

insertAtRange :: Grid a -> a -> Coord -> Coord -> Grid a
insertAtRange (Grid d) v (xa, ya) (xb, yb) = Grid $ heady ++ [headx xs ++ middlex ++ lastx xs | xs <- middley] ++ lasty
  where heady = take ya d
        middley = drop ya $ take (yb + 1) d
        lasty = drop (yb + 1) d
        headx xs = take xa xs
        middlex = drop xa $ take (xb + 1) $ repeat v
        lastx xs = drop (xb + 1) xs
insertAtRange (SGrid s d) v a b = SGrid s $ ungrid $ insertAtRange (Grid d) v a b

dropCol :: Int -> Grid a -> Grid a
dropCol n g = setData g $ map (drop n) $ ungrid g

takeCol :: Int -> Grid a -> Grid a
takeCol n g = setData g $ map (take n) $ ungrid g

dropRow :: Int -> Grid a -> Grid a
dropRow n g = setData g $ drop n $ ungrid g

takeRow :: Int -> Grid a -> Grid a
takeRow n g = setData g $ take n $ ungrid g

diagonal :: Grid a -> [a]
diagonal g = diagonal' $ ungrid g
  where diagonal' [] = []
        diagonal' gc = (head $ head gc):(diagonal' $ map tail $ tail gc)

-- flip the whole grid left-right
flipX :: Grid a -> Grid a
flipX g = setData g $ map reverse $ ungrid g

-- flip the whole grid upside down
flipY :: Grid a -> Grid a
flipY g = setData g $ reverse $ ungrid g

-- rotate the whole grid 90° clockwise
rotate :: Grid a -> Grid a
rotate g = setData g $ L.transpose $ reverse $ ungrid g

-- transpose the whole grid
transpose :: Grid a -> Grid a
transpose g = setData g $ L.transpose $ ungrid g

