module Modulemy where

  import System.Directory (doesFileExist)
  import Data.List

  ex1 :: Show a => Int -> [a] -> String
  ex1 n xs
    | n <= 0    = "error"
    | otherwise = show (result n xs)
    where
      result _ [] = []
      result n xs = take n xs : result n (drop n xs)

  ex2 :: [[Int]]
  ex2 = groupTriplesBySum pythagoreanTriples
    where
      pythagoreanTriples :: [(Int, Int, Int)]
      pythagoreanTriples = [(a, b, c) | c <- [2,4..200], b <- [2,4..c], a <- [2,4..b], a < b, b < c, a^2 + b^2 == c^2]
      
      tripleWithSum :: (Int, Int, Int) -> [Int]
      tripleWithSum (a, b, c) = [a, b, c, a + b + c]

      groupTriplesBySum :: [(Int, Int, Int)] -> [[Int]]
      groupTriplesBySum triples =
          let withSums = map tripleWithSum triples
              sorted = sortBy (\x y -> compare (last x) (last y)) withSums
              grouped = groupBy (\x y -> last x == last y) sorted
          in concat grouped

  ex3 :: Eq a => [a] -> [a] -> [Int]
  ex3 xs ys = go 0 xs ys
      where
        go _ [] _ = []
        go _ _ [] = []
        go n (x:xs) (y:ys)
          | x == y    = n : go (n+1) xs ys
          | otherwise = go (n+1) xs ys

  ex4 :: String -> String -> IO ()
  ex4 input output = do
    inputExists <- doesFileExist input
    if not inputExists
      then error $ "Файл " ++ input ++ " не существует!"
      else do
        contents <- readFile input
        let linesList = lines contents
        let nonUnique = nub [x | x <- linesList, length (filter (== x) linesList) > 1]
        writeFile output (unlines nonUnique)