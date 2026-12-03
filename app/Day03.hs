module Day03 where

main :: IO ()
main = do
  content <- readFile "inputs/day03.txt"
  let input = build content
  let result1 = resolve1 input
  print result1
  print $ (result1 + resolve2 input)

build :: String -> [String]
build = lines

resolve1 :: [String] -> Int
resolve1 forest =
  length squares
  where
    -- rectungles = [
    --   ((i0,j0), (i1,j1)) |
    --   i0 <- [0..(rows-1)],
    --   j0 <- [0..(columns-1)],
    --   i1 <- [(i0+1)..(rows-1)],
    --   j1 <- [(j0+1)..(columns-1)],
    --   forest !! i0 !! j0 == '#',
    --   forest !! i1 !! j0 == '#',
    --   forest !! i0 !! j1 == '#',
    --   forest !! i1 !! j1 == '#' ]
    squares = [
      ((i0,j0), (i0+len,j0+len)) |
      i0 <- [0..(rows-1)],
      j0 <- [0..(columns-1)],
      len <- [1..min rows columns],
      i0 + len < rows , j0 + len < columns,
      forest !! i0 !! j0 == '#',
      forest !! (i0 + len) !! j0 == '#',
      forest !! i0 !! (j0 + len) == '#',
      forest !! (i0 + len) !! (j0 + len) == '#']
    rows = length forest
    columns = length $ head forest

resolve2 :: [String] -> Int
resolve2 forest =
  length squares
  where
    squares = [
      ((i0,j0), (vector_i,vector_j)) |
      i0 <- [0..(rows-1)],
      j0 <- [0..(columns-1)],
      vector_i <- [1..rows],
      vector_j <- [1..columns],
      i0 + vector_i < rows , j0 + vector_j < columns,
      i0 - vector_j >= 0 , j0 + vector_i < columns,
      i0 + vector_i - vector_j >= 0, i0 + vector_i - vector_j < rows,
      j0 + vector_i + vector_j >= 0, j0 + vector_i + vector_j < columns,
      forest !! i0 !! j0 == '#',
      forest !! (i0 + vector_i) !! (j0 + vector_j) == '#',
      forest !! (i0 - vector_j) !! (j0 + vector_i) == '#',
      forest !! (i0 + vector_i - vector_j) !! (j0 + vector_i + vector_j) == '#']
    rows = length forest
    columns = length $ head forest
