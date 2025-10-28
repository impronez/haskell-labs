module Main where

import Boat
import System.IO

-- отображение решения
displaySolution :: Maybe Position -> IO ()
displaySolution Nothing = putStrLn "Решение не найдено!"
displaySolution (Just solution) = case solution of
    L left right hist -> do
        putStrLn "Решение найдено!"
        putStrLn $ "Левый берег: " ++ show left
        putStrLn $ "Правый берег: " ++ show right
        putStrLn $ "История ходов: " ++ hist
    R left right hist -> do
        putStrLn "Решение найдено!"
        putStrLn $ "Левый берег: " ++ show left
        putStrLn $ "Правый берег: " ++ show right
        putStrLn $ "История ходов: " ++ hist

checkSolution :: String -> Position -> Position -> IO ()
checkSolution name start goal = do
    putStrLn $ replicate 40 '-'
    putStrLn $ "Задача: " ++ name
    putStrLn $ "Начало: " ++ show start
    putStrLn $ "Цель: " ++ show goal
    let solution = findSolution start goal
    displaySolution solution

-- данные задач
problems :: [(String, Position, Position)]
problems = 
    [ ("1. Фермер перевозит волка, козла и капусту на другой берег", 
       L [Wolf, Goat, Cabbage] [] "", 
       R [] [Wolf, Goat, Cabbage] ""),
      
      ("2. Фермер перевозит волка, козла и капусту на другой берег, а сам возвращается", 
       L [Wolf, Goat, Cabbage] [] "", 
       L [] [Wolf, Goat, Cabbage] ""),
      
      ("3. Фермер перевозит на другой берег волка и козла, а капуста уже находится на том берегу", 
       L [Wolf, Goat] [Cabbage] "", 
       R [] [Wolf, Goat, Cabbage] ""),
      
      ("4. Фермер перевозит на другой берег волка и козла, а капусту оставляет", 
       L [Wolf, Goat, Cabbage] [] "", 
       R [Cabbage] [Wolf, Goat] ""),
      
      ("5. Фермер перевозит на другой берег волка и капусту, а козёл уже ждет на том берегу", 
       L [Wolf, Cabbage] [Goat] "", 
       R [] [Wolf, Goat, Cabbage] "")
    ]

-- главная функция
main :: IO ()
main = do
    putStrLn "Решение задачи 'Волк, коза и капуста'"
    putStrLn "Решаем все варианты задачи:"
    
    -- Решаем каждую задачу
    mapM_ (\(name, start, goal) -> checkSolution name start goal) problems