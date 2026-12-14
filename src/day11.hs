module Day11 where

import Parsing
import Data.List (sort)

data Op = Add | Sub deriving (Show, Eq, Ord)

type Instr = (Int, Op, Maybe (Int, Ordering))

charToComp :: Char -> Ordering
charToComp '>' = GT
charToComp '<' = LT
charToComp _ = error "Unexpected comparison symbol"

parseLine :: Parser Instr
parseLine = do
    _ <- string "acc = "
    (n, op) <- parsePlus <|> parseSub
    cmp <- parseCond <|> (do return Nothing)
    return (n,op,cmp)
    where parsePlus :: Parser (Int, Op)
          parsePlus = do
            _ <- string "acc + "
            m <- int
            return (m, Add)
          parseSub :: Parser (Int, Op)
          parseSub = do
            m <- int
            _ <- string " - acc"
            return (m, Sub)
          parseCond :: Parser (Maybe (Int, Ordering))
          parseCond = do
            _ <- string " if acc "
            compChar <- char '>' <|> char '<'
            _ <- char ' '
            m <- int
            return $ Just (m, charToComp compChar)

applyInstr :: Int -> Instr -> Int
applyInstr acc (m, op, Nothing) = 
    case op of
        Add -> acc + m
        Sub -> m - acc
applyInstr acc (m, op, Just (l, c)) = if compare acc l == c then applyInstr acc (m,op,Nothing) else acc

applyReverse :: (Int, Int) -> (Int, Op) -> (Int, Int)
applyReverse (l,u) (m, Add) = (l-m, u-m)
applyReverse (l,u) (m, Sub) = (m-u, m-l)

reverseCheck :: (Int, Ordering) -> (Int, Int) -> [(Int, Int)]
reverseCheck (x,GT) (l,u)= if u < x + 1 then [] else [(max l (x+1), u)]
reverseCheck (x,LT) (l,u)= if l > x - 1 then [] else [(l,min u (x-1))]
reverseCheck _ _ = error "Unexpected Ordering"

reverseInstr :: (Int, Int) -> Instr -> [(Int, Int)]
reverseInstr (l,u) (m, op, Nothing) = [applyReverse (l,u) (m,op)]
reverseInstr (l,u) (m, op, Just (x, c)) = 
    let pre_image = reverseCheck (x,c) $ applyReverse (l,u) (m,op)
    in case (compare l x == c, compare u x == c) of
        (False, False) -> (l,u) : pre_image
        (True, True) -> pre_image
        (True, False) -> (x,u) : pre_image
        (False, True) -> (l,x) : pre_image

combine :: [(Int, Int)] -> [(Int, Int)]
combine [] = []
combine [x] = [x]
combine ((l,u):(l',u'):rest) = if l' <= u + 1 then (combine $ (l,max u u'):rest) else (l,u):(combine $ (l',u'):rest)

runReverse :: Instr -> [(Int, Int)] -> [(Int, Int)]
runReverse instr ranges = combine $ sort $ concat $ (flip reverseInstr instr) <$> ranges

getScore :: (Int, Int) -> Int
getScore (l,u) = u - l + 1

run :: String -> (Int, Int)
run str =
  let insts = parseRecover parseLine <$> lines str
  in (foldl applyInstr 2026 insts, sum $ getScore <$> foldr runReverse [(2026,2026)] insts)