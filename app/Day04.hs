module Day04 where

main :: IO ()
main = do
  content <- readFile "inputs/day04.txt"
  let input = build content
  print input
  print $ resolve1 input
  print $ resolve2 input

build :: String -> [String]
build = lines

resolve1 :: [String] -> Int
resolve1 = sum . map numInstrucs

numInstrucs :: String -> Int
numInstrucs barcode = numInsTry barcode 1

numInsTry :: String -> Int -> Int
numInsTry barcode reps =
  if check barcode (take reps barcode) then reps
  else numInsTry barcode (reps + 1)

check :: String -> String -> Bool
check [] _ = True
check barcode h =
  checked && check (drop len barcode) new_h
  where
    len = length h
    (new_h, checked) = littleCheck (take len barcode) h ""

littleCheck :: String -> String -> String -> (String, Bool)
littleCheck "" _ acc = (acc, True)
littleCheck (x:xs) (y:ys) acc
  | x == y = littleCheck xs ys (acc ++ [x])
  | x == '?' = littleCheck xs ys (acc ++ [y])
  | y == '?' = littleCheck xs ys (acc ++ [x])
  | otherwise = ("", False)

resolve2 :: [String] -> Int
resolve2 = numInstrucs . foldl (++) ""
