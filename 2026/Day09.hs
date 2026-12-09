module Main where

import Geometry
import Utilities

import Control.Monad
import Data.List
import Data.Maybe
import Data.Map (Map, (!))
import qualified Data.Map as Map

-- Input processing

type Input = Map Position (Maybe Tile)
data Tile
    = Vertical
    | Horizontal
    | BelowRight
    | BelowLeft
    | AboveRight
    | AboveLeft
    deriving (Eq, Ord, Show)

parse :: String -> Input
parse s = Map.fromList [(p, getTile c) | (p, c) <- readGrid s, c /= '#']

getTile :: Char -> Maybe Tile
getTile '.' = Nothing
getTile '|' = Just Vertical
getTile '-' = Just Horizontal
getTile 'F' = Just BelowRight
getTile '7' = Just BelowLeft
getTile 'L' = Just AboveRight
getTile 'J' = Just AboveLeft
getTile _ = error "bad tile"

showCircuit :: Map Position (Maybe Tile) -> String
showCircuit = showGrid '#' . Map.map (maybe '.' showTile)

showTile :: Tile -> Char
showTile Vertical = '|'
showTile Horizontal = '-'
showTile BelowRight = 'F'
showTile BelowLeft = '7'
showTile AboveRight = 'L'
showTile AboveLeft = 'J'

-- Part One

data Direction = Above | Below | DLeft | DRight
    deriving (Bounded, Enum, Eq, Ord, Show)

opposite :: Direction -> Direction
opposite Above = Below
opposite Below = Above
opposite DLeft = DRight
opposite DRight = DLeft

step :: Direction -> Position
step Above = Position 0 (-1)
step Below = Position 0 1
step DLeft = Position (-1) 0
step DRight = Position 1 0

-- Tiles and directions

connect :: Direction -> Tile -> Bool
connect Above Vertical = True
connect Above AboveRight = True
connect Above AboveLeft = True
connect Below Vertical = True
connect Below BelowRight = True
connect Below BelowLeft = True
connect DLeft Horizontal = True
connect DLeft AboveLeft = True
connect DLeft BelowLeft = True
connect DRight Horizontal = True
connect DRight AboveRight = True
connect DRight BelowRight = True
connect _ _ = False

makeTile :: [Direction] -> Maybe Tile
makeTile [Above, Below] = Just Vertical
makeTile [DLeft, DRight] = Just Horizontal
makeTile [Below, DRight] = Just BelowRight
makeTile [Below, DLeft] = Just BelowLeft
makeTile [Above, DRight] = Just AboveRight
makeTile [Above, DLeft] = Just AboveLeft
makeTile _ = Nothing

tileDirections :: Tile -> [Direction]
tileDirections Vertical = [Above, Below]
tileDirections Horizontal = [DLeft, DRight]
tileDirections BelowRight = [Below, DRight]
tileDirections BelowLeft = [Below, DLeft]
tileDirections AboveRight = [Above, DRight]
tileDirections AboveLeft = [Above, DLeft]

-- Inferring tiles from the fact that each tile has exactly two directions

allInferences :: Map Position (Maybe Tile) -> Map Position (Maybe Tile)
allInferences = whileJust makeInferences

makeInferences ::
    Map Position (Maybe Tile) -> Maybe (Map Position (Maybe Tile))
makeInferences m
  | null new = Nothing
  | otherwise = Just (addInferences m new)
  where
    new = inferences1 m

addInferences ::
    Map Position (Maybe Tile) -> [(Position, Tile)] -> Map Position (Maybe Tile)
addInferences m new = Map.union (Map.fromList (map (fmap Just) new)) m

inferences1 :: Map Position (Maybe Tile) -> [(Position, Tile)]
inferences1 m =
    [(p, t) | (p, Nothing) <- Map.assocs m, t <- maybeToList (infer m p)]

-- Fill in a blank tile if either
-- (a) two neighbours present connecting wires, or
-- (b) only two neighbours could present connecting wires.
infer :: Map Position (Maybe Tile) -> Position -> Maybe Tile
infer m p = makeTile known_ds `mplus` makeTile possible_ds
  where
    known_ds = connectedDirections m p
    possible_ds = sort (known_ds ++ blankDirections m p)

connectedDirections :: Map Position (Maybe Tile) -> Position -> [Direction]
connectedDirections m p =
    [d | d <- allValues,
        Just t <- maybeToList (Map.lookup (p .+. step d) m),
        connect (opposite d) t]

blankDirections :: Map Position (Maybe Tile) -> Position -> [Direction]
blankDirections m p =
    [d | d <- allValues, Nothing <- maybeToList (Map.lookup (p .+. step d) m)]

solve1 :: Input -> Int
solve1 = totalPrintTime . allInferences

totalPrintTime :: Map Position (Maybe Tile) -> Int
totalPrintTime = sum . map printTime . Map.assocs

printTime :: (Position, Maybe Tile) -> Int
printTime (Position x y, Just t) = (1 + 1000*x + y) * basePrintTime t
printTime (_, Nothing) = 0

basePrintTime :: Tile -> Int
basePrintTime Vertical = 2
basePrintTime Horizontal = 3
basePrintTime BelowRight = 5
basePrintTime BelowLeft = 7
basePrintTime AboveRight = 11
basePrintTime AboveLeft = 13

testInput :: String
testInput = "\
    \...#..\n\
    \......\n\
    \F...F.\n\
    \L..7..\n\
    \......\n\
    \...#..\n\
    \"

tinyInput :: String
tinyInput = "\
    \F-7\n\
    \|#|\n\
    \L-J\n\
    \"

largerInput :: String
largerInput = "\
    \..........\n\
    \.|.F..|...\n\
    \..|....-..\n\
    \...L.F-..J\n\
    \L...#...-.\n\
    \.....-...|\n\
    \..7#L..|..\n\
    \|.........\n\
    \..||..-.-.\n\
    \..........\n\
    \"

tests1 :: [(String, Int)]
tests1 = [(testInput, 290521), (tinyInput, 50104), (largerInput, 1853455)]

-- Part Two

-- Extending basic inference using the stipulation that all tiles form
-- a single circuit

allInferences2 :: Map Position (Maybe Tile) -> Map Position (Maybe Tile)
allInferences2 = whileJust makeInferences2

makeInferences2 ::
    Map Position (Maybe Tile) -> Maybe (Map Position (Maybe Tile))
makeInferences2 m
  | null new1 && null new2 = Nothing
  | otherwise = Just (addInferences m' new2)
  where
    new1 = inferences1 m
    m' = allInferences (addInferences m new1)
    new2 = moreInferences m'

-- A loose end is an unidentified cell with an incoming wire.
data LooseEnd = LooseEnd Position Direction [Direction]
    deriving (Eq, Ord, Show)

looseEnds :: Map Position (Maybe Tile) -> [LooseEnd]
looseEnds m =
    [end | (p, Nothing) <- Map.assocs m, end <- maybeToList (looseEnd m p)]

looseEnd :: Map Position (Maybe Tile) -> Position -> Maybe LooseEnd
looseEnd m p = case connectedDirections m p of
    [d] -> Just (LooseEnd p d (blankDirections m p))
    _ -> Nothing

-- After basic inference, if the two loose ends of a strand are adjacent,
-- connecting them would create a short cycle, and can thus be disallowed.
moreInferences :: Map Position (Maybe Tile) -> [(Position, Tile)]
moreInferences m =
    [(p, t) |
        LooseEnd p d ds <- looseEnds m,
        let p' = otherEnd m p d,
        distance p p' == 1,
        let reduced_ds = [d | d <- ds, p .+. step d /= p'],
        length reduced_ds == 1,
        t <- maybeToList (makeTile (sort (d:reduced_ds)))]

-- the other end of a strand
otherEnd :: Map Position (Maybe Tile) -> Position -> Direction -> Position
otherEnd m p d = case m!p' of
    Nothing -> p'
    Just t ->
        otherEnd m p' (head (filter (/= opposite d) (tileDirections t)))
  where
    p' = p .+. step d

solve2 :: Input -> Int
solve2 = totalPrintTime . allInferences2

tests2 :: [(String, Int)]
tests2 = [(testInput, 662985), (largerInput, 2663193)]

main :: IO ()
main = do
    s <- readFile "input/09.txt"
    let input = parse s
    putStr (unlines (failures "solve1" (solve1 . parse) tests1))
    print (solve1 input)
    putStr (unlines (failures "solve2" (solve2 . parse) tests2))
    print (solve2 input)
