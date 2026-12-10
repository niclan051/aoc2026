import Control.Arrow ((***))
import Data.Char (isSpace)
import Data.List (dropWhileEnd)

type Coord = (Int, Int)

shiftOrigin :: Coord -> Coord -> Coord
shiftOrigin (x0, y0) (x, y) = (x + x0, y + y0)

type Square = (Coord, Coord, Coord, Coord)

mapSquare :: (Coord -> Coord) -> Square -> Square
mapSquare f (p1, p2, p3, p4) = (f p1, f p2, f p3, f p4)

generateSquare :: Int -> Square
generateSquare side = ((0, 0), (0, side), (side, 0), (side, side))

generateForPoint :: Int -> Coord -> [Square]
generateForPoint side0 origin@(x0, y0) = [mapSquare (shiftOrigin origin) $ generateSquare side | side <- [1 .. sideRange - 1]]
  where
    sideRange = min (side0 - x0) (side0 - y0)

generatePoints :: Int -> [Coord]
generatePoints side = [(x, y) | x <- [0 .. side - 1], y <- [0 .. side - 1]]

generateAll :: Int -> [Square]
generateAll side = [generateForPoint side point | point <- generatePoints side] >>= id

checkCoord :: [[Char]] -> Coord -> Bool
checkCoord input (x, y) = (input !! y) !! x == '#'

checkSquare :: [[Char]] -> Square -> Bool
checkSquare input square@(p1, p2, p3, p4) = all (checkCoord input) [p1, p2, p3, p4]

count :: Int -> [[Char]] -> Int
count side board = length $ filter (checkSquare board) $ generateAll side

main :: IO ()
main = do
  input <- dropWhileEnd isSpace <$> readFile "input"
  let board = lines input
  let side = length board
  let count = length $ filter (checkSquare board) $ generateAll side
  print count
