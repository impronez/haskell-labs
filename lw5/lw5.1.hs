main :: IO()
main = do
  putStrLn "Enter start value:"
  startValue <- readLn
  putStrLn "Enter elements count:"
  count <- readLn
  putStrLn "Enter multiplicity:"
  multiple <- readLn
  
  let adjustedStart = ((startValue + multiple - 1) `div` multiple) * multiple
  let result = take count [adjustedStart, adjustedStart + multiple..]
  print result