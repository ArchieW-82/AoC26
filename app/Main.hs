module Main (main) where
import qualified Day1 as Day1
import qualified Day2 as Day2
import qualified Day3 as Day3
import qualified Day10 as Day10
import qualified Day11 as Day11

main :: IO ()
main = do
  input1 <- readFile "./inp/day1.in"
  print $ Day1.run input1
  input2 <- readFile "./inp/day2.in"
  print $ Day2.run input2
  input3 <- readFile "./inp/day3.in"
  print $ Day3.run input3
  input10 <- readFile "./inp/day10.in"
  print $ Day10.run input10
  input11 <- readFile "./inp/day11.in"
  print $ Day11.run input11