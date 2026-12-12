module Main where

import Geometry
import Graph
import Parser
import Utilities

import Control.Applicative
import Data.Maybe
import Data.Map (Map, (!))
import qualified Data.Map as Map
import Data.Set (Set)
import qualified Data.Set as Set

-- Input processing

type Input = Map Name Room
type Name = Char
type Room = (Map Position Name, Set Position)

parse :: String -> Input
parse = Map.fromList . map (parseRoom . paragraphs) . sections

parseRoom :: [String] -> (Name, Room)
parseRoom [room_name, recursive, mundane] =
    (name, (recursive_doors, mundane_space))
  where
    name = runParser room room_name
    room = string "Room \"" *> (letter <|> digit) <* string "\":\n"
    recursive_doors = Map.fromList (readGrid recursive)
    mundane_space = Set.fromList [p | (p, c) <- readGrid mundane, c == '.']
parseRoom _ = error "malformed room description"

--sections separated by two blank lines
sections :: String -> [String]
sections "" = []
sections "\n" = []
sections "\n\n" = []
sections ('\n':'\n':'\n':cs) = "\n":sections cs
sections (c:cs) = case sections cs of
    [] -> [[c, '\n']]
    s:ss -> (c:s):ss

-- Part One

-- distances between doors of all mundane rooms
mundaneDistances :: Map Name Room -> Map Name (Map Position [(Int, Position)])
mundaneDistances = Map.map (distances . snd)

-- distances between doors of a mundane room
distances :: Set Position -> Map Position [(Int, Position)]
distances ps =
    Map.fromList [(p1, bs) |
        p1 <- Set.elems ps, onSide p1, let bs = sides p1, not (null bs)]
  where
    bbox = boundingBox ps
    Position xmin ymin = minCorner bbox
    Position xmax ymax = maxCorner bbox
    sides p1 =
        [(d, p2) | (d, ps') <- drop 1 $ zip [0..] (bfs (move ps) [p1]),
            p2 <- ps',
            onSide p2]
    onSide (Position x y) = x == xmin || x == xmax || y == ymin || y == ymax

-- possible moves in the maze
move :: Set Position -> Position -> [Position]
move ps p = [p' | u <- unitVectors, let p' = p .+. u, Set.member p' ps]

-- expand all rooms using the recursive rule
-- Major simplifying assumption: only doors in the middle of each side
-- of an expanded room are used.
expandRooms ::
    Map Name Room ->
    Map Name (Map Position [(Int, Position)]) ->
    Map Name (Map Position [(Int, Position)])
expandRooms rooms roomDists = Map.map (expandRoom roomDists . fst) rooms

-- expand a room using the recursive rule
expandRoom ::
    Map Name (Map Position [(Int, Position)]) ->
    Map Position Name -> Map Position [(Int, Position)]
expandRoom roomDists cellMap =
    Map.fromList [(p1, edgesFrom p1) | p1 <- Map.keys edges, doorway p1]
  where
    -- minCorners are all zero
    inner_bbox = boundingBox (concatMap Map.keys (Map.elems roomDists))
    Position inner_xmax inner_ymax = maxCorner inner_bbox
    subroom_offset (Position x y) =
        Position (x*(inner_xmax+1)) (y*(inner_ymax+1))
    -- edges connecting doorways of subrooms
    edges = Map.fromList
        [(offset .+. p, map (fmap (offset .+.)) ((1, outside p):es)) |
            (subroom_pos, n) <- Map.assocs cellMap,
            let offset = subroom_offset subroom_pos,
            m <- maybeToList (Map.lookup n roomDists),
            (p, es) <- Map.assocs m]
    -- single step outside the tile
    outside (Position x y)
      | x == 0 = Position (-1) y
      | y == 0 = Position x (-1)
      | x == inner_xmax = Position (x+1) y
      | otherwise = Position x (y+1)
    -- dimensions of the expanded room
    outer_bbox = boundingBox (Map.keys cellMap)
    Position outer_xmax outer_ymax = maxCorner outer_bbox
    big_xmax = (outer_xmax + 1)*(inner_xmax + 1) - 1
    big_ymax = (outer_ymax + 1)*(inner_ymax + 1) - 1
    -- only consider doorways in the middle of each side
    doorway (Position x y) =
        (x == 0 || x == big_xmax) && y == ymid ||
        x == xmid && (y == 0 || y == big_ymax)
      where
        xmid = big_xmax `div` 2
        ymid = big_ymax `div` 2
    -- compound edges to other doorways of the expanded room
    edgesFrom p =
        [(d, p') |
            (d, p') <- shortestPaths (flip (Map.findWithDefault []) edges) [p],
            doorway p', p' /= p]

solve1 :: Input -> Int
solve1 rooms =
    across $ flip expandRoom (fst (rooms!'T')) $
        times 8 (expandRooms rooms) $ mundaneDistances rooms

-- path distance from the doorway on the left to the one opposite
across :: Map Position [(Int, Position)] -> Int
across dists =
    head [d |
        (Position x1 y1, es) <- Map.assocs dists, x1 == 0,
        (d, Position _ y2) <- es, y1 == y2]

testInput :: String
testInput = "\
    \Room \"T\":\n\
    \\n\
    \92tt9\n\
    \2929t\n\
    \TTt2T\n\
    \ttt29\n\
    \99t9t\n\
    \\n\
    \##.##\n\
    \##..#\n\
    \..#..\n\
    \#...#\n\
    \##.##\n\
    \\n\
    \\n\
    \Room \"t\":\n\
    \\n\
    \t9tt9\n\
    \9t2tt\n\
    \t9t9t\n\
    \tt22t\n\
    \9tt29\n\
    \\n\
    \##.##\n\
    \##..#\n\
    \..#..\n\
    \#..##\n\
    \##.##\n\
    \\n\
    \\n\
    \Room \"9\":\n\
    \\n\
    \92229\n\
    \ttt9t\n\
    \t2ttt\n\
    \t9t29\n\
    \9tt9t\n\
    \\n\
    \##.##\n\
    \###.#\n\
    \..#..\n\
    \#.###\n\
    \##.##\n\
    \\n\
    \\n\
    \Room \"2\":\n\
    \\n\
    \92299\n\
    \222t2\n\
    \222t2\n\
    \9t222\n\
    \29229\n\
    \\n\
    \##.##\n\
    \#..##\n\
    \..#..\n\
    \##..#\n\
    \##.##\n\
    \"

tests1 :: [(String, Int)]
tests1 = [(testInput, 19472200)]

-- no Part Two on the last day

main :: IO ()
main = do
    s <- readFile "input/12.txt"
    let input = parse s
    putStr (unlines (failures "solve1" (solve1 . parse) tests1))
    print (solve1 input)
