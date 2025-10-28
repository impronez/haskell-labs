module Boat where

import Data.List

-- объект
data Item = Wolf | Goat | Cabbage
 deriving (Show, Eq, Ord)

-- положение: где человек-лодка + кто на левом берегу + кто на правом + лог истории
data Position = L [Item] [Item] String | R [Item] [Item] String
 deriving Show

-- два положения одинаковые, если все одинаковое, кроме лога
instance Eq Position where
 (==) (L l1 r1 _) (L l2 r2 _) = l1 == l2 && r1 == r2
 (==) (R l1 r1 _) (R l2 r2 _) = l1 == l2 && r1 == r2
 _ == _ = False

-- неправильная компания
wrongCompany c =
 null ([Goat, Cabbage] \\ c) ||
 null ([Goat, Wolf] \\ c)

-- неправильная позиция: без контроля человека остается плохая компания
wrongPosition (L left right _) = wrongCompany right
wrongPosition (R left right _) = wrongCompany left

-- шаг переправы с берега на берег с кем-нибудь: какие варианты можно получить
step (L left right hist) =
 [R left right (hist++"Move Right, ")] ++
 [R (left \\ [who]) (sort $ who:right) (hist++"Take "++show who++" Right, ")
 | who <- left]
step (R left right hist) =
 [L left right (hist++"Move Left, ")] ++
 [L (sort $ who:left) (right \\ [who]) (hist++"Take "++show who++" Left, ")
 | who <- right]

-- очередь поиска
queue old [] = old
queue old (p:ps) = queue (p:old) (nub $ ps ++ candidates) where
 candidates = filter (not.wrongPosition) (step p) \\ old

-- поиск решения
findSolution :: Position -> Position -> Maybe Position
findSolution start goal = 
    case dropWhile (/= goal) (queue [] [start]) of
        [] -> Nothing  -- решение не найдено
        (x:_) -> Just x  -- решение найдено