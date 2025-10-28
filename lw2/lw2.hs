-- task 0
do_my_list :: Int-> [Int]
do_my_list n = [n | n <- [n..(n + n - 1)]]

-- task 1
oddEven :: [a] -> [a]
oddEven [] = []
oddEven [x] = [x]
oddEven (x:y:xs) = y : x : oddEven xs

-- task 2
insert :: [a] -> a -> Int -> [a]
insert xs x n = let (ys, zs) = splitAt n xs in ys ++ [x] ++ zs

-- task 3
listSumm :: Num a => [a] -> [a] -> [a]
listSumm [] ys = ys
listSumm xs [] = xs
listSumm (x:xs) (y:ys) = x + y : listSumm xs ys

-- task 4
position :: Eq a => [a] -> a ->  Int
position xs x = case [i | (y, i) <- zip xs [0..], y == x] of
    []    -> -1
    (i:_) -> i 

-- task 5
summ1 :: Int -> Int
summ1 n | n < 1 = 0
        | n == 1 = 1
        | otherwise = n + summ1 (n - 1)

-- task 6
summ2 :: Int -> Int
summ2 n = sum [n - x | x <- [1..n]]