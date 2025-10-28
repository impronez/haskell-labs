import System.Environment (getArgs)
import System.Directory (doesFileExist)
import System.IO
import Data.List (delete, isInfixOf)
import Data.Char(isDigit)
import Data.List (isPrefixOf)

viewFile :: String -> IO ()
viewFile inFileName = do
    content <- readFile inFileName
    putStrLn $ "File " ++ inFileName ++ " contains:"
    putStrLn content

addStringToFile :: String -> String -> IO ()
addStringToFile inFileName newContent = do
  appendFile inFileName (newContent)
  putStrLn ("In file " ++ inFileName ++ " added string: " ++ newContent)

removeLineFromFile :: String -> Int -> IO ()
removeLineFromFile inputFileName lineNumber = do
  if lineNumber <= 0
  then putStrLn "Invalid line number"
  else do
    input <- readFile inputFileName
    let lineList = lines input
    if lineNumber > length lineList
    then putStrLn "Line number is greater than number of lines in file"
    else do
      let line = lineList !! (lineNumber - 1)
      let output = unlines $ delete line lineList
      writeFile inputFileName output
      putStrLn $ "From file " ++ inputFileName ++ " removed line with number " ++ show lineNumber

copyFileWithoutEmptyStrings :: String -> IO ()
copyFileWithoutEmptyStrings inputFileName = do
  input <- readFile inputFileName
  let output = unlines . filter (not . null) . lines $ input
  let outputFileName = "copy_" ++ inputFileName
  writeFile outputFileName output
  putStrLn $ "Not empty strings from file " ++ inputFileName ++ "copied to file " ++ outputFileName

copyFileWithCharReplacement :: String -> Char -> Char -> IO ()
copyFileWithCharReplacement inputFileName oldChar newChar = do
  input <- readFile inputFileName
  let output = map (\c -> if c == oldChar then newChar else c) input
  let outputFileName = "replaced_" ++ inputFileName
  writeFile outputFileName output
  putStrLn $ "File copied to " ++ outputFileName
  putStrLn $ "Replaced all '" ++ [oldChar] ++ "' with '" ++ [newChar] ++ "'"


main :: IO ()
main = do
  args <- getArgs
  if length args < 1
  then putStrLn "Use :main [input_file_name]"
  else do
    let [inputFileName] = args
    inputFileExists <- doesFileExist inputFileName
    if not inputFileExists
    then putStrLn $ "File " ++ inputFileName ++ " does not exist"
    else do
      putStrLn "Select operation: 1 - view file, 2 - add string to file, 3 - remove string from file, 4 - copy file without empty string, 5 - copy file with char replacement"
      operation <- getLine
      case (operation) of
        "1" -> viewFile inputFileName
        "2" -> do
            putStrLn "Enter string to add: "
            newString <- getLine
            addStringToFile inputFileName newString
        "3" -> do
            putStrLn "Enter line number for remove: "
            lineNumber <- getLine
            removeLineFromFile (inputFileName) (read (lineNumber) :: Int)
        "4" -> do
            copyFileWithoutEmptyStrings inputFileName
        "5" -> do
            putStrLn "Enter source char for replacement: "
            oldCharLine <- getLine
            putStrLn "Enter target char for replacement: "
            newCharLine <- getLine

            case (oldCharLine, newCharLine) of
              ([oldChar], [newChar]) -> copyFileWithCharReplacement inputFileName oldChar newChar
              _ -> putStrLn "Error: Please enter exactly one character for each replacement"
        _ -> putStrLn "Неверная операция"