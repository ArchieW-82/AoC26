module Day3 where
import Data.Set (Set)
import qualified Data.Set as Set
import Data.List (tails)

type Coord = (Int, Int)

getCoords :: [String] -> [Coord]
getCoords rows = [(r,c) | (r,row) <- zip [0..] rows, (c,'#') <- zip [0..] row]

filterValid :: Coord -> Coord -> Bool
filterValid (r1,c1) (r2,c2) = r2 >= r1 && c2 > c1

filterGridAligned :: Coord -> Coord -> Bool
filterGridAligned (r1,c1) (r2,c2) = r2 == r1 && c2 > c1

validSquare :: Set Coord -> Coord -> Coord -> Bool
validSquare points (a,b) (x,y) =
    let diff_row = x - a
        diff_col = y - b
        p3 = (x + diff_col, y - diff_row)
        p4 = (a + diff_col, b - diff_row)
    in Set.member p3 points && Set.member p4 points

findSq :: (Coord -> Coord -> Bool) -> [Coord] -> Int
findSq pr xs =
    let points = Set.fromDistinctAscList xs
    in length [() | (p1 : rest) <- tails xs, p2 <- rest, pr p1 p2, validSquare points p1 p2]

run :: String -> (Int, Int)
run input = 
    let coords = getCoords $ lines input
    in (findSq filterGridAligned coords, findSq filterValid coords)