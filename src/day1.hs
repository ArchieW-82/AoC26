module Day1 where
import Data.List (sort, group, sortOn)

groupOccs :: [Int] -> [(Int, Int)]
groupOccs = sortOn snd . map (\xs@(x:_) -> (x, length xs)) . group . sort

part1 :: [(Int, Int)] -> Int 
part1 lst = product $ fst <$> take 3 (reverse lst)

part2 :: [(Int, Int)] -> Int
part2 lst = product $ fst <$> take 3 lst

run :: String -> (Int, Int)
run input = 
    let parsed = groupOccs $ (\x -> read x :: Int) <$> lines input
    in (part1 parsed, part2 parsed)
