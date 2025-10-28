-- import Data.List -- concat
-- import Data.Char -- isDigit
-- import Data.Map -- Map.size
-- import Data.Map -- Map.member
-- import Data.Set -- Set.empty

-- Кастомные функции (немодульные)
module LW4 (myConcat, myIsDigit, mySize, myMember, myEmpty) where

  import qualified Data.Map as Map
  import qualified Data.Set as Set

  myConcat :: [[a]] -> [a]
  myConcat xss = [x | xs <- xss, x <- xs]

  myIsDigit :: Char -> Bool
  myIsDigit x = x `elem` ['0'..'9']

  mySize :: Map.Map k v -> Int
  mySize map = count (Map.toAscList map)
    where
      count [] = 0
      count (x:xs) = 1 + count xs

  myMember :: Ord k => k -> Map.Map k a -> Bool
  myMember key map = any (\(k, _) -> k == key) (Map.toList map)

  myEmpty :: Ord a => Set.Set a
  myEmpty = Set.fromList []