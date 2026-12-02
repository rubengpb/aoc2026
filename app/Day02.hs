module Day02 where

import Debug.Trace

main :: IO ()
main = do
  content <- readFile "inputs/day02.txt"
  let input = build content
  print $ resolve1 input
  print $ resolve2 input

build :: String -> [(Char, Int)]
build = init . map (\l -> (l, leterPosition l))

leterPosition :: Char -> Int
leterPosition 'r' = 1
leterPosition 'o' = 2
leterPosition 'y' = 3
leterPosition 'g' = 4
leterPosition 'b' = 5
leterPosition 'v' = 6
leterPosition _ = -666666

resolve1 :: [(Char, Int)] -> Int
resolve1 [] = 0
resolve1 xs = move (map snd xs) 1 0

move :: [Int] -> Int -> Int -> Int
move [] _ steps = steps
move (p:ps) current steps = trace (show steps) $ move ps p (steps + distance current p)

distance :: Int -> Int -> Int
distance current next
  | pre_d > 0 = pre_d
  | otherwise = 6 + pre_d
  where pre_d = next - current

resolve2 :: [(Char, Int)] -> Int
resolve2 _ = 0
