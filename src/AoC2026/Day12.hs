{-# LANGUAGE FlexibleInstances, TypeSynonymInstances, FlexibleContexts, MultiParamTypeClasses #-}
module AoC2026.Day12
  ( part1
  , part2
  , tests
  ) where

import Prelude hiding (foldl) -- use foldl' instead of foldl

import Data.List (sort)
import Data.Map (Map (..), empty, fromList, insert, keys, toList, (!))
import Data.Maybe (isNothing, fromJust)

import AoC (Solver, Tests)
import AoC.Dijkstra
  ( Distance (..)
  , GName (..)
  , GGraph (..)
  , dijkstra
  )
import AoC.Grid
  ( Coord (..)
  , Direction (..)
  , Grid (..)
  , backwards
  , coords
  , go
  , inGrid
  , maxCoord
  , (#!)
  )
import AoC.Parsec
  ( ParsecT (..)
  , Stream (..)
  , parse
  , right
  , lookAhead
  , eof
  , newline
  , string
  , space
  , char
  , many1
  , anyChar
  , noneOf
  , (<|>)
  , (<?>)
  )
import AoC.Util (andF, between)

import AoC.Trace (idtrace)

directions :: [Direction]
directions = [U, R, D, L]

type Label = Char
type RecursiveRoom = Grid Label

data Tile = Wall
          | Space
  deriving (Eq)

instance Show Tile where
  show Wall = "📦"
  show Space = "  "

type MundaneRoom = Grid Tile

data Room = Room Label RecursiveRoom MundaneRoom
  deriving (Show, Eq)

label :: Room -> Label
label (Room l _ _) = l

recursiveRoom :: Room -> RecursiveRoom
recursiveRoom (Room _ rr _) = rr

mundaneRoom :: Room -> MundaneRoom
mundaneRoom (Room _ _ mr) = mr

labelRoomPair :: Room -> (Label, Room)
labelRoomPair r@(Room l _ _) = (l, r)

type RoomsM = Map Label Room

quoteP :: Stream s m Char => ParsecT s u m Char
quoteP =     (char '"')
         <?> "(quoteP '\"')"

labelP :: Stream s m Char => ParsecT s u m Label
labelP =     (anyChar)
         <?> "(labelP)"

data End = LF
         | EOF
  deriving (Show, Eq)

newlineOrEof :: Stream s m Char => ParsecT s u m End
newlineOrEof =     (lookAhead eof >> return EOF)
               <|> (newline >> return LF)
               <?> "(newlineOrEof)"

recursiveRoomP :: Stream s m Char => [[Label]] -> ParsecT s u m (Grid Label)
recursiveRoomP prevlines =     (many1 (noneOf "\n") >>= \line -> newlineOrEof >> recursiveRoomP (line:prevlines) >>= return)
                           <|> (newlineOrEof >> return (Grid prevlines))
                           <?> "(recursiveRoomP)"

tileP :: Stream s m Char => ParsecT s u m Tile
tileP =     (char '#' >> return Wall)
        <|> (char '.' >> return Space)
        <?> "(tileP)"

mundaneRoomP :: Stream s m Char => [[Tile]] -> ParsecT s u m (Grid Tile)
mundaneRoomP prevlines =     (many1 tileP >>= \line -> newlineOrEof >> mundaneRoomP (line:prevlines) >>= return)
                         <|> (newlineOrEof >> return (Grid prevlines))
                         <?> "(mundaneRoomP)"

roomP :: Stream s m Char => ParsecT s u m Room
roomP =     (string "Room" >> space >> quoteP >> labelP >>= \l -> quoteP >> char ':' >> newline >>
  newline >>
    recursiveRoomP [] >>= \recursiveRoom ->
      mundaneRoomP [] >>= \mundaneRoom ->
        newlineOrEof >>
          return (Room l recursiveRoom mundaneRoom))
        <?> "(roomP)"

roomsP :: Stream s m Char => RoomsM -> ParsecT s u m RoomsM
roomsP rs =     (lookAhead eof >> return rs)
            <|> (roomP >>= (roomsP . flip (uncurry insert) rs . labelRoomPair) >>= return)
            <?> "(roomsP)"

-- <!-- Dijkstra stuff at mundane level
instance GName Coord
instance GGraph MundaneRoom Coord where
  nodes mroom = filter ((==) Space . (#!) mroom) $ coords mroom
  edges mroom c = map (flip (,) 1) $ filter (flip andF [inGrid mroom, (==) Space . (#!) mroom]) $ map (flip go c) directions
-- -->

isSpace :: MundaneRoom -> Coord -> Bool
isSpace mroom c = Space == mroom #! c

-- Each side happens to only have one entry
entry :: Coord -> Room -> Direction -> Coord
entry (mx, my) (Room _ _ mroom) d | d == U = head $ filter (isSpace mroom) $ map (flip (,) 0) [0..mx]
                                  | d == L = head $ filter (isSpace mroom) $ map ((,) 0) [0..my]
                                  | d == D = head $ filter (isSpace mroom) $ map (flip (,) my) [0..mx]
                                  | d == R = head $ filter (isSpace mroom) $ map ((,) mx) [0..my]

roomPaths :: Coord -> Room -> [((Label, Direction), Map (Label, Direction) Distance)]
roomPaths mc r = map findPaths directions
  where e = entry mc r
        df = dijkstra $ mundaneRoom r
        l = label r
        findPaths a = ((l, a), fromList $ filter ((/=) Infinity . snd) $ map (\b -> ((l, b), df (e a) (e b))) directions)

type MundanePaths = Map (Label, Direction) (Map (Label, Direction) Distance)

type Rooms = (Coord, [Coord], RoomsM)

measureRooms :: RoomsM -> Rooms
measureRooms rooms = (mc, [(x, y) | x <- [0..fst mc], y <- [0..snd mc]], rooms)
  where mc = maxCoord $ mundaneRoom $ rooms ! 'T'

paths :: Rooms -> MundanePaths
paths (mc, _, rooms) = fromList $ concat $ map rps $ keys rooms
  where rps l = roomPaths mc (rooms ! l)

-- TODO this needs to not be recursive somehow
type Location = [(Label, Coord)]

locLabel :: Location -> Label
locLabel = fst . head

xy :: Location -> Coord
xy = snd . head

parent :: Location -> Location
parent = tail

isT :: Location -> Bool
isT [] = True
isT _ = False

room :: Rooms -> Location -> Room
room (_, _, rs) loc = rs ! locLabel loc

(+!+) :: Rooms -> Location -> Label
(+!+) rooms loc | isT loc = 'T'
                | otherwise = recursiveRoom r #! xy loc
  where r = room rooms loc

location :: Rooms -> Location -> Coord -> Location
location rooms p c = (rooms +!+ p, c):p

inBounds :: Rooms -> Coord -> Bool
inBounds ((mx, my), _, _) (x, y) = between 0 mx x && between 0 my y

goExp :: Rooms -> Location -> Direction -> Maybe Location
goExp rooms@((mx, my), _, _) loc d | isT loc = Nothing
                                | outOfBounds && isT p = Nothing
                                | outOfBounds && isNothing pnc = Nothing
                                | outOfBounds = Just $ location rooms (fromJust pnc) $ modCoord nc
                                | otherwise = Just $ location rooms p nc
  where nc = go d $ xy loc
        p = parent loc
        pnc = goExp rooms p d
        modCoord (x, y) = (mod x mx, mod y my)
        outOfBounds = not $ inBounds rooms nc

type MundaneLocation = (Location, Direction)

startLocations :: Rooms -> Int -> [Location] -> [MundaneLocation]
startLocations _ 0 ls = map (flip (,) L) ls
startLocations rooms@((_, my), _, _) n ls = startLocations rooms (n - 1) $ concat $ map locs ls
  where locs p = map (location rooms p . (,) 0) [0..my]

endLocations :: Rooms -> Int -> [Location] -> [MundaneLocation]
endLocations _ 0 ls = map (flip (,) R) ls
endLocations rooms@((mx, my), _, _) n ls = endLocations rooms (n - 1) $ concat $ map locs ls
  where locs p = map (location rooms p . (,) mx) [0..my]

type Level = Int
type ExpandedRooms = (Level, Rooms, MundanePaths)

expandRooms :: Int -> Rooms -> ExpandedRooms
expandRooms lvl rooms = (lvl, rooms, paths rooms)

nodes' :: Rooms -> Level -> [Location]
nodes' _ (-1) = [[]]
nodes' rooms@(_, cs, _) lvl = [location rooms p c | p <- nodes' rooms $ lvl - 1, c <- cs]

-- <!-- Dijkstra stuff
instance GName MundaneLocation
instance GGraph ExpandedRooms MundaneLocation where
  nodes (lvl, rooms, _) = [(l, d) | l <- nodes' rooms lvl, d <- directions]
  edges (_, rooms, pths) (l, d) | isNothing nb = es
                                | otherwise = ((fromJust nb, backwards d), Dist 1):es
    where es = map (labelToLocation l) $ toList (pths ! (locLabel l, d))
          labelToLocation l ((_, d), dst) = ((l, d), dst)
          nb = goExp rooms l d
-- -->

shortestPath :: ExpandedRooms -> Distance
shortestPath ers@(lvl, rooms, _) = head $ sort [df s e | s <- starts, e <- ends]
  where starts = startLocations rooms lvl [[]]
        ends = endLocations rooms lvl [[]]
        df = dijkstra ers

part1 :: Solver
part1 = show . shortestPath . expandRooms 8 . measureRooms . right . parse (roomsP empty) "(input)"

part2 :: Solver
part2 = ("Not yet solved!\n" ++) . show . length . lines

tests :: Tests
tests =
  [ show . length . lines
  ]

