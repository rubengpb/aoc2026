module Day01 where

import Data.List (sort, group, sortBy)
import Debug.Trace

main :: IO ()
main = do
  content <- readFile "inputs/day01.txt"
  let input = build content
  print $ resolve1 input
  print $ resolve2 input

build :: String -> [Int]
build s = map read $ lines s

resolve1 :: [Int] -> Int
resolve1 xs = product $ map fst $ take 3 $ sortBy (\(_,f1) (_,f2) -> compare f2 f1) $ frecuencies xs

frecuencies :: [Int] -> [(Int, Int)]
frecuencies xs = map (\l -> (head l, length l)) $ group $ sort xs

resolve2 :: [Int] -> Int
resolve2 xs = product $ map fst $ take 3 $ sortBy (\(_,f1) (_,f2) -> compare f1 f2) $ frecuencies xs
