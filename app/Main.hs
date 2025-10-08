module Main where

import System.Environment (getArgs, getProgName)


main :: IO ()
main = do
    cliArgs <- getArgs
    let mFilePath = parseArguments cliArgs
    maybe
        (printHelpText "Missing filename")
        (\filePath -> putStrLn filePath)    
        mFilePath


readLines :: FilePath -> IO [String]
readLines filepath = do
    contents <- readFile filepath
    return (lines contents)

parseArguments :: [String] -> Maybe FilePath
parseArguments [filePath] = Just filePath
parseArguments _ = Nothing

fromMaybe :: a -> Maybe a -> a
fromMaybe _ (Just v) = v
fromMaybe d Nothing  = d

printHelpText :: String -> IO ()
printHelpText msg = do
  putStrLn (msg ++ "\n")
  progName <- getProgName
  putStrLn ("Usage: " ++ progName ++ " <filename>")

interactiveLines :: Int -> IO ()
interactiveLines counter = do
    line <- getLine
    if null line 
        then return ()
    else do 
        putStrLn (show counter ++ ". " ++ line)
        interactiveLines (counter + 1)