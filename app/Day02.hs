module Day02 where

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
leterPosition _ = error "incorrect input"

resolve1 :: [(Char, Int)] -> Int
resolve1 [] = 0
resolve1 xs = move (map snd xs) 1 0

move :: [Int] -> Int -> Int -> Int
move [] _ steps = steps
move (p:ps) current steps = move ps p (steps + distance current p)

distance :: Int -> Int -> Int
distance current next
  | pre_d > 0 = pre_d
  | otherwise = 6 + pre_d
  where pre_d = next - current

-- If we have all the leters, the aritmethic is enoght
-- 25 - 5 for each step from leter to leter
-- 6 - the initial jump
-- 6 - for each jump to the letter to the same letter
resolve2 :: [(Char, Int)] -> Int
resolve2 xs = 25 + 6 + 6 * (length xs - 6)
