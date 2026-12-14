module Day10 where

import Data.Set (Set)
import qualified Data.Set as Set
import Data.List (transpose)
import Data.List.Split (splitOn)
import Data.Sequence (Seq (..), (><))
import qualified Data.Sequence as Seq
import Data.Map (Map)
import qualified Data.Map as Map
import Algorithm.Search (aStar)

type Coord = (Int, Int)

parseLine :: [Char] -> String -> [Int]
parseLine chars str = [c | (c,ch) <- zip [0..] str, ch `elem` chars]

parseGrid :: [String] -> Set Coord
parseGrid strs = Set.fromList $ [(r,c) | (r,row) <- zip [0..] strs, c <- parseLine ['.','@','S'] row]

getStarts :: String -> [Coord]
getStarts s = zip (repeat 1) $ parseLine ['@'] s

getShelters :: Int -> String -> [Coord]
getShelters r s = zip (repeat r) $ parseLine ['S'] s

parseInput :: String -> (Set Coord, [Coord], [Coord])
parseInput str =
    let rows = lines str
    in (parseGrid rows, getStarts $ rows !! 1, getShelters (length rows - 2) $ rows !! (length rows - 2))

move :: Coord -> [Coord]
move (r,c) = [(r-1,c),(r+1,c),(r,c-1),(r,c+1)]

move2 :: Set Coord -> [Coord] -> [[Coord]]
move2 grid coords = 
    let a = map (zip coords) (transpose $ move <$> coords) 
    in map (map (\(y,z) -> if Set.member z grid then z else y)) a

bfs :: Set Coord -> [Coord] -> Map Coord Int
bfs grid start = checkNext (Seq.fromList (zip start (repeat 0))) (Map.fromList (zip start (repeat 0)))
    where
        checkNext :: Seq (Coord, Int) -> Map Coord Int -> Map Coord Int
        checkNext Empty visited = visited
        checkNext ((x, d) :<| queue) visited = 
                let unvisited_ns = filter (\y -> not $ Map.member y visited) $ filter (\y -> Set.member y grid) $ move x 
                in checkNext (queue >< (Seq.fromList $ zip unvisited_ns (repeat $ d+1))) (Map.insert x d visited)

costEstim :: Map Coord Int -> [Coord] -> Int
costEstim dists state = maximum $ (dists Map.!) <$> state

part1 :: String -> Int
part1 str = 
    let (grid, starts, shelters) = parseInput str
        bfs_runs = bfs grid <$> (\x -> [x]) <$> starts
        shelter_dists = (\(dists, shelter) -> dists Map.! shelter) <$> zip bfs_runs shelters
    in sum shelter_dists

solveGrid2 :: String -> Int
solveGrid2 str =
    let (grid, starts, shelters) = parseInput str
        bfs_estim = bfs grid shelters
        res = aStar (move2 grid) (const (const 1)) (costEstim bfs_estim) (== shelters) starts
    in case res of
        Nothing -> error "Part 2: Path to shelter not found."
        Just (c,_) -> c

run :: String -> (Int, Int)
run str = 
    let input = splitOn "\n\n" str
    in (product $ part1 <$> input, product $ solveGrid2 <$> input)