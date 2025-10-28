import System.Environment (getArgs)
import Data.Char (isPunctuation)
import Data.Maybe (listToMaybe)
import Control.Monad (when)

main :: IO ()
main = do
  args <- getArgs
  when (length args /= 2) (error "Specify the source and target file names")
  let [sourceFile, targetFile] = args
  
  putStrLn "Enter a replacement character for punctuation marks:"
  newPunctuation <- getLine

  case listToMaybe newPunctuation of
    Nothing -> error "The replacement string cannot be empty"
    Just replacementChar -> do
      content <- readFile sourceFile
      let newContent = map (\c -> if isPunctuation c then replacementChar else c) content
      writeFile targetFile newContent