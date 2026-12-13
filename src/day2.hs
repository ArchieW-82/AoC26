module Day2 where

charToInt :: Char -> Int
charToInt 'r' = 6
charToInt 'o' = 1
charToInt 'y' = 2
charToInt 'g' = 3
charToInt 'b' = 4
charToInt 'v' = 5
charToInt _ = error "Invalid Char"

getDistance' :: (Int, Int) -> Int -> (Int, Int)
getDistance' (s,c) c'
    | c == c' = (s + 6, c')
    | otherwise = (s + (mod (c' - c) 6), c')

part1 :: String -> Int
part1 str = fst $ foldl' getDistance' (0,6) s'
    where s' = charToInt <$> str

part2 :: String -> Int
part2 "" = 0
part2 str = 6 * (length str - 1) + minimum (charToInt <$> str)

run :: String -> (Int, Int)
run inp = (part1 inp, part2 inp)