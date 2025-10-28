module Loop where

import Prelude hiding (Either(..)) 
import Data.Char (isDigit)
import Game

data GameState = GameState {
    currentGame :: Game,
    gameHistory :: [Int]
}

data Query = Quit | Play Move | Help | MainMenu | ShowStats


-- Основные функции

play :: IO ()
play = greetings >> mainMenuLoop (GameState initGame [])

mainMenuLoop :: GameState -> IO ()
mainMenuLoop gameState = showMainMenu >> getLine >>= processMainMenuCommand gameState

setup :: GameState -> IO GameState
setup gameState = do
    putStrLn "Начнём новую игру?"
    putStrLn "Укажите сложность (положительное целое число): "
    input <- getLine
    case readInt input of
        Just n -> do
            game <- shuffle n
            return $ gameState { currentGame = game }
        Nothing -> setup gameState

gameLoop :: GameState -> IO ()
gameLoop gameState
    | isGameOver (currentGame gameState) = do
        let moves = moveCount (currentGame gameState)
        showResults moves (currentGame gameState)
        let newHistory = moves : gameHistory gameState
        mainMenuLoop (gameState { gameHistory = newHistory })
    | otherwise = do
        showGame (currentGame gameState)
        askForMove >>= reactOnMove gameState

-- Запросы пользователя

reactOnMove :: GameState -> Query -> IO ()
reactOnMove gameState query = case query of
    Quit      -> quit
    Play m    -> gameLoop $ gameState { currentGame = move m (currentGame gameState) }
    MainMenu  -> mainMenuLoop gameState
    ShowStats -> showStatistics gameState >> mainMenuLoop gameState
    Help      -> showHelp >> mainMenuLoop gameState

askForMove :: IO Query
askForMove = showAsk >>
    getLine >>= maybe askAgain return . parseQuery 
    where askAgain = wrongMove >> askForMove


parseQuery :: String -> Maybe Query
parseQuery x = case x of
    "up"    -> Just $ Play Up
    "u"     -> Just $ Play Up
    "down"  -> Just $ Play Down 
    "d"     -> Just $ Play Down 
    "left"  -> Just $ Play Left
    "l"     -> Just $ Play Left
    "right" -> Just $ Play Right
    "r"     -> Just $ Play Right
    "menu"  -> Just $ MainMenu
    "m"     -> Just $ MainMenu
    _       -> Nothing
    

readInt :: String -> Maybe Int
readInt n 
    | all isDigit n = Just $ read n
    | otherwise     = Nothing

processMainMenuCommand :: GameState -> String -> IO ()
processMainMenuCommand gameState cmd = case cmd of
    "1" -> setup gameState >>= gameLoop
    "2" -> showHelp >> mainMenuLoop gameState
    "3" -> showStatistics gameState >> mainMenuLoop gameState
    "4" -> quit
    _   -> putStrLn "Неверная команда. Попробуйте снова!" >> mainMenuLoop gameState


-- Ответы пользователю

greetings :: IO ()
greetings = putStrLn "Привет! Это игра пятнашки"


showMainMenu :: IO ()
showMainMenu = do
    putStrLn "Главное меню:"
    putStrLn "   1. Начать новую игру"
    putStrLn "   2. Помощь"
    putStrLn "   3. Статистика предыдущих игр"
    putStrLn "   4. Выход"
    putStr "Выберите пункт: "


showHelp :: IO ()
showHelp = putStrLn "Помощь по игре пятнашки:" >>
    putStrLn "Цель игры - расположить пронумерованные клетки в порядке возрастания," >>
    putStrLn "используя пустую клетку для перемещения соседних клеток." >>
    remindMoves

showResults :: Int -> Game -> IO ()
showResults moves game = do
    showGame game
    putStrLn $ "Игра окончена! Ваше количество ходов:  " ++ show moves ++ ""


showGame :: Game -> IO ()
showGame = putStrLn . show 

showStatistics :: GameState -> IO ()
showStatistics gameState = do
    let history = gameHistory gameState
    if null history
        then putStrLn "Пока нет завершённых игр"
        else do
            putStrLn $ "Количество завершённых игр: " ++ show (length history)
            putStrLn "История игр:"
            -- Простой цикл по истории с нумерацией
            let displayGame (gameNum, moves) = 
                    putStrLn $ "   Игра №" ++ show gameNum ++ ". Количество ходов: " ++ show moves
            mapM_ displayGame (zip [1..] (reverse history))


wrongMove :: IO ()
wrongMove = putStrLn "Не могу распознать ход." >> remindMoves


showAsk :: IO ()
showAsk = putStrLn "Ваш ход: "

remindMoves :: IO ()
remindMoves = mapM_ putStrLn talk
    where talk = [
            "Возможные ходы пустой клетки:",
            "   left     или l       -- налево",
            "   right    или r       -- направо",
            "   up       или u       -- вверх",
            "   down     или d       -- вниз",
            "Другие действия:",
            "   menu     или m      -- выход в главное меню"]

quit :: IO ()
quit = putStrLn "До встречи." >> return ()