module Day05 where

import Data.List (isInfixOf)
import Data.List.Split (splitOn)
import Numeric (showOct)

main :: IO ()
main = do
  content <- readFile "inputs/day05.txt"
  let input = build content
  print $ resolve1 input
  print $ resolve2 input

data Button =
  Simple Int
  | Mult Int
  | Div Int
  | Sust Char Char
  | Oct
  | Bksp
  deriving (Eq, Show)

build :: String -> [Button]
build input = map (buildButtons . tail . init)  $ words input

buildButtons :: String -> Button
buildButtons code
  | head code == '*' = Mult (read $ tail code)
  | head code == '/' = Div (read $ tail code)
  | "->" `isInfixOf` code = let [a,b] = splitOn "->"code in Sust (head a) (head b)
  | code == "oct" = Oct
  | code == "bksp" = Bksp
  | otherwise = Simple (read code)

resolve1 :: [Button] -> Int
resolve1 = sum . deleteDups . map (finalOp 0) . (generateLists 3)

generateLists :: Int -> [a] -> [[a]]
generateLists 0 _ = [[]]
generateLists n bs = lists_n_1 ++ [(b:bs_n1) | b <- bs, bs_n1 <- lists_n_1, length bs_n1 == n - 1]
  where
    lists_n_1 = generateLists (n-1) bs

finalOp :: Int -> [Button] -> Int
finalOp x [] = x
finalOp x (b:bs) = finalOp (operate b x) bs

operate :: Button -> Int -> Int
operate (Simple x) acc = acc * 10 + x
operate (Mult x) acc = acc * x
operate (Div x) acc = acc `div` x
operate (Sust x y) acc = read $ map (\l -> if l == x then y else l) (show acc)
operate Oct acc = read $ showOct acc ""
operate Bksp acc = acc `div` 10

deleteDups :: Eq a => [a] -> [a]
deleteDups []     = []
deleteDups (x:xs) = x : deleteDups (filter (/= x) xs)

resolve2 :: [Button] -> Int
resolve2 bs = sum $ newResults bs [0]

newResults :: [Button] -> [Int]-> [Int]
newResults bs rs
  | length rs == length new_rs = rs
  | otherwise = newResults bs new_rs
  where
    new_rs = deleteDups $ [operate2 b r | b <- bs, r <- rs]

operate2 :: Button -> Int -> Int
operate2 b acc
  | temp > 9999 = acc
  | otherwise = temp
  where
    temp = operate b acc
