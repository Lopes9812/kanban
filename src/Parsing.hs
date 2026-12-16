module Parsing
    ( parseBoard, boardToCSV, parseId, parseDeadline, parseDependencies, parseDependencyInput
    ) where

import Data.Char (isDigit, isSpace)
import Data.List (dropWhileEnd, intercalate)
import Text.Read (readMaybe)
import Domain (checkedBoard, validDate, validTitle)
import Model

-- Reading as Integer first prevents a large number from wrapping around an Int.
parseId :: String -> Either String TaskId
parseId text
    | all isDigit text, Just n <- readMaybe text, n > 0, n <= toInteger (maxBound :: Int) =
        Right (fromInteger n)
    | otherwise = Left "Expected a positive ID"

parseDeadline :: String -> Either String (Maybe String)
parseDeadline "" = Right Nothing
parseDeadline "-" = Right Nothing
parseDeadline date
    | validDate date = Right (Just date)
    | otherwise = Left "Invalid date (use YYYY-MM-DD)"

parseDependencies :: String -> Either String [TaskId]
parseDependencies = mapM parseId . words

-- In the menu, blank input keeps the current links and only n clears them.
parseDependencyInput :: [TaskId] -> String -> Either String [TaskId]
parseDependencyInput current text
    | all isSpace text = Right current
    | text == "n" = Right []
    | otherwise = parseDependencies text

parseStatus :: String -> Either String Status
parseStatus "Todo" = Right Todo
parseStatus "Doing" = Right Doing
parseStatus "Done" = Right Done
parseStatus _ = Left "Expected Todo, Doing or Done"

parsePriority :: String -> Either String Priority
parsePriority "Low" = Right Low
parsePriority "Medium" = Right Medium
parsePriority "High" = Right High
parsePriority _ = Left "Expected Low, Medium or High"

-- Read all rows before checking links. A task may refer to a later row.
parseBoard :: String -> Either String Board
parseBoard text = do
    tasks <- mapM parseLine rows
    checkedBoard tasks
    where
        rows = zip [1 :: Int ..] (lines text)
        parseLine :: (Int, String) -> Either String Task
        parseLine (n, line) =
            case parseTask (dropWhileEnd (== '\r') line) of
                Left err -> Left ("Line " ++ show n ++ ": " ++ err)
                Right task -> Right task

parseTask :: String -> Either String Task
parseTask line = do
    fields <- case dropWhile isDigit line of
        '|':_ -> demoFields line
        _ -> csvFields line
    case fields of
        [number, name, state, level, date, ids] -> do
            tid <- parseId number
            if validTitle name then return () else Left "Invalid task title"
            st <- parseStatus state
            pr <- parsePriority level
            due <- parseDeadline date
            deps <- parseDependencies ids
            return (Task tid name st pr due deps)
        _ -> Left "Expected six fields"

-- The original demo uses pipes between fields and commas between IDs.
demoFields :: String -> Either String [String]
demoFields line =
    case split '|' line of
        [number, name, state, level, date, ids]
            | null ids -> Right [number, name, state, level, date, ""]
            | any (all isSpace) (split ',' ids) -> Left "Empty dependency ID"
            | otherwise -> Right [number, name, state, level, date, unwords (split ',' ids)]
        _ -> Left "Expected six fields"
    where
        split :: Eq a => a -> [a] -> [[a]]
        split sep text =
            case break (== sep) text of
                (first, []) -> [first]
                (first, _:rest) -> first : split sep rest

-- One record per line. A doubled quote inside a quoted field is a literal quote.
csvFields :: String -> Either String [String]
csvFields ('"':rest) = quoted [] rest
    where
        quoted :: String -> String -> Either String [String]
        quoted _ [] = Left "Unclosed quote"
        quoted acc ('"':'"':xs) = quoted ('"' : acc) xs
        quoted acc ('"':xs) = nextField (reverse acc) xs
        quoted acc (x:xs) = quoted (x : acc) xs
csvFields text
    | '"' `elem` field = Left "Unexpected quote"
    | otherwise = nextField field rest
    where
        (field, rest) = break (== ',') text

nextField :: String -> String -> Either String [String]
nextField field "" = Right [field]
nextField field (',':xs) = do
    fields <- csvFields xs
    return (field : fields)
nextField _ _ = Left "Expected a comma after the closing quote"

boardToCSV :: Board -> String
boardToCSV = unlines . map taskToCSV
    where
        taskToCSV :: Task -> String
        taskToCSV task = intercalate ","
            [ show (taskId task), quote (title task), show (status task)
            , show (priority task), maybe "" id (deadline task)
            , unwords (map show (dependencies task))
            ]
        quote :: String -> String
        quote name = "\"" ++ concatMap escape name ++ "\""
        escape :: Char -> String
        escape '"' = "\"\""
        escape c = [c]
