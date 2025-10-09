module Lib(prettyNumberedLines, PadMode(..), numberAllLines, numberNonEmptyLines, numberAndIncrementNonEmptyLines) where
import Data.Char (isPrint, isSeparator)


type NumberedLine = (Maybe Int , String)
type NumberedLines = [NumberedLine]



prettyNumberedLines :: PadMode -> NumberedLines -> [String]
prettyNumberedLines mode lineNums =
    let (numbers, text) = unzip lineNums
        numberStrings = map (maybe "" show) numbers 
        maxLength = maximum (map length numberStrings)
        paddedNumbers = map (pad mode maxLength) numberStrings
    in zipWith (\n l -> n ++ " " ++ l) paddedNumbers text

numberLines :: (String -> Bool) -> (String -> Bool) -> [String] -> NumberedLines
numberLines shouldIncr shouldNumber str = 
    let aux :: Int -> [String] -> NumberedLines
        aux _ [] = []
        aux counter (x:xs) = 
            let mNumbering = if shouldNumber x then Just counter else Nothing
                nextCounter = if shouldIncr x then counter + 1 else counter
            in (mNumbering, x) : aux nextCounter xs
    in aux 1 str

-- numberAllLines :: [String] -> NumberedLines
-- numberAllLines values = 
--     let aux :: Int -> [String] -> NumberedLines
--         aux _ [] = []
--         aux counter (x:xs) = (Just counter, x) : aux (counter + 1) xs
--     in aux 1 values

numberAllLines :: [String] -> NumberedLines
numberAllLines  = numberLines (const True) (const True) 

numberNonEmptyLines :: [String] -> NumberedLines
numberNonEmptyLines = numberLines (const True) isNonEmpty 

numberAndIncrementNonEmptyLines :: [String] -> NumberedLines
numberAndIncrementNonEmptyLines = numberLines isNonEmpty isNonEmpty

isEmpty :: String -> Bool
isEmpty str = 
    null str || all (\s -> not (isPrint s) || isSeparator s) str 

isNonEmpty :: String -> Bool
isNonEmpty = not . isEmpty



data PadMode = PadLeft | PadRight

pad :: PadMode -> Int -> String -> String
pad mode n str =
    let diff = n - length str
        padding = replicate diff ' '
    in case mode of 
        PadLeft -> padding ++ str
        PadRight -> str ++ padding 

padLeft :: Int -> String -> String
padLeft = pad PadLeft

padRight :: Int -> String -> String
padRight = pad PadRight

padCenter :: Int -> String -> String
padCenter n str = padLeft (n `div` 2) str ++ padRight (n `div` 2) str




-- my own impl of imp String operators
lines' :: String -> [String]
lines' xs =
    let (word, rest) = break (== '\n') xs
    in word : case rest of
        []     -> []
        (_:rs) -> lines' rs
        
unlines' :: [String] -> String
unlines' = foldl (\acc line -> acc ++ line ++ "\n") "" 

words' :: String -> [String]
words' xs = 
    let (word, rest) = break (== ' ') xs
    in word : case rest of 
        [] -> []
        (_:rs) -> words' rs

unwords' :: [String] -> String
unwords' = foldl (\acc word -> acc ++ word ++ " ") "" 

zip' :: [a] -> [b] -> [(a,b)]
zip' _ [] = []
zip' [] _ = []
zip' (x:xs) (y:ys) = (x,y) : zip' xs ys

zipWith' :: (a -> b -> c) -> [a] -> [b] -> [c]
-- zipWith' ctrlFunc xs ys = 
--     let zipValue = zip' xs ys
--         performOper [] = []
--         performOper ((a, b):zs) = ctrlFunc a b : performOper zs
--     in performOper zipValue
zipWith' f xs ys = [f x y | (x,y) <- zip' xs ys]

zipFromZipWith :: [a] -> [b] -> [(a,b)]
zipFromZipWith = zipWith' (,)