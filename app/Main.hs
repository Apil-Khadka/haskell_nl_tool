module Main where

import System.Environment (getArgs, getProgName)

import Lib
import Data.Maybe (mapMaybe)


main :: IO ()
main = do
    cliArgs <- getArgs
    if "--help" `elem` cliArgs
        then printHelpText ""
    else do
        let (mFilePath, options) = parseArguments cliArgs
            numberFunction
                | NumberAndIncrement `elem` options = numberAndIncrementNonEmptyLines
                | SkipEmptyLines `elem` options = numberNonEmptyLines
                | otherwise = numberAllLines

            padMode =
                if LeftAlign `elem` options
                    then PadRight
                    else PadLeft

            aux filePath = do
                fileLines <- readLines filePath
                let numbered = numberFunction fileLines
                    prettyNumbered = prettyNumberedLines padMode numbered
                    revNumbered = numberFunction (reverse fileLines)
                    revPretty = reverse (prettyNumberedLines padMode revNumbered)
                mapM_
                    putStrLn
                    (if ReverseNumbering `elem` options
                        then revPretty
                        else prettyNumbered)

        maybe
            (printHelpText "Missing filename")
            aux
            mFilePath




data LineNumberOption = ReverseNumbering | NumberAndIncrement | Help | SkipEmptyLines | LeftAlign deriving (Eq)

lnOptionFromString :: String -> Maybe LineNumberOption
lnOptionFromString "--reverse" = Just ReverseNumbering
lnOptionFromString "--number-and-increment" = Just NumberAndIncrement
lnOptionFromString "--help" = Just Help
lnOptionFromString "--skip-empty" = Just SkipEmptyLines
lnOptionFromString "--left-align" = Just LeftAlign

lnOptionFromString _ = Nothing

parseArguments :: [String] -> (Maybe FilePath, [LineNumberOption])
parseArguments args = case reverse args of
    [] -> (Nothing, [])
    (filename : options) -> (Just filename , mapMaybe lnOptionFromString options)

readLines :: FilePath -> IO [String]
readLines filepath = do
    contents <- readFile filepath
    return (lines contents)


fromMaybe :: a -> Maybe a -> a
fromMaybe _ (Just v) = v
fromMaybe d Nothing  = d

printHelpText :: String -> IO ()
printHelpText msg = do
  putStrLn (msg ++ "\n")
  progName <- getProgName
  putStrLn ("Usage: " ++ progName ++ " <options> <filename>")
  putStrLn "Options:"
  putStrLn "  --reverse                Reverse line numbering order"
  putStrLn "  --number-and-increment   Number and increment only non-empty lines"
  putStrLn "  --skip-empty             Skip numbering empty lines"
  putStrLn "  --left-align             Left align line numbers"
  putStrLn "  --help                   Show this help message"
  putStrLn "\nIf no options are provided, all lines will be numbered sequentially."

interactiveLines :: Int -> IO ()
interactiveLines counter = do
    line <- getLine
    if null line 
        then return ()
    else do 
        putStrLn (show counter ++ ". " ++ line)
        interactiveLines (counter + 1)

mapM' :: (a -> IO b) -> [a] -> IO [b]
mapM' _ [] = return []
mapM' f (x:xs) = do
    _ <- f x 
    mapM' f xs

mapM_' :: (a -> IO b) -> [a] -> IO ()
mapM_' f xs = do
    _ <- mapM' f xs
    return ()