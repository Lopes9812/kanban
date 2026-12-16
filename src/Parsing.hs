module Parsing
    ( parseBoard, boardToCSV, parseId, parseDeadline, parseDependencies, parseDependencyInput
    ) where

import Data.Char (isDigit, isSpace)
import Data.List (dropWhileEnd, intercalate)
import Text.Read (readMaybe)
import Domain (checkedBoard, validDate, validTitle)
import Model

-- Check the range before converting to Int.
parseId :: String -> Either String TaskId
parseId text
    | not (all isDigit text) = invalid
    | otherwise =
        case readMaybe text :: Maybe Integer of
            Just n | n > 0 && n <= limit -> Right (fromInteger n)
            _ -> invalid
    where
        limit = toInteger (maxBound :: TaskId)
        invalid :: Either String TaskId
        invalid = Left "Expected a positive ID"

parseDeadline :: String -> Either String (Maybe String)
parseDeadline "" = Right Nothing
parseDeadline "-" = Right Nothing
parseDeadline date
    | validDate date = Right (Just date)
    | otherwise = Left "Invalid date (use YYYY-MM-DD)"

parseDependencies :: String -> Either String [TaskId]
parseDependencies text = parseIds (words text)
    where
        parseIds :: [String] -> Either String [TaskId]
        parseIds [] = Right []
        parseIds (first:rest) = do
            tid <- parseId first
            others <- parseIds rest
            return (tid : others)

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

-- A task can refer to an ID on a later line.
parseBoard :: String -> Either String Board
parseBoard text = do
    tasks <- parseLines 1 (lines text)
    checkedBoard tasks
    where
        parseLines :: Int -> [String] -> Either String Board
        parseLines _ [] = Right []
        parseLines n (line:rest) =
            case parseTask (dropWhileEnd (== '\r') line) of
                Left err -> Left ("Line " ++ show n ++ ": " ++ err)
                Right task -> do
                    others <- parseLines (n + 1) rest
                    return (task : others)

parseTask :: String -> Either String Task
parseTask line = do
    fields <- if demo then Right (split '|' line) else csvFields line
    case fields of
        [number, name, state, level, date, links] -> do
            ids <- if demo then demoIds links else Right links
            tid <- parseId number
            if validTitle name then Right () else Left "Invalid task title"
            taskStatus <- parseStatus state
            taskPriority <- parsePriority level
            due <- parseDeadline date
            deps <- parseDependencies ids
            return (Task tid name taskStatus taskPriority due deps)
        _ -> Left "Expected six fields"
    where
        demo = case dropWhile isDigit line of
            '|':_ -> True
            _ -> False

-- The original demo uses commas between IDs.
demoIds :: String -> Either String String
demoIds "" = Right ""
demoIds text
    | any (all isSpace) parts = Left "Empty dependency ID"
    | otherwise = Right (unwords parts)
    where
        parts = split ',' text

split :: Char -> String -> [String]
split sep text =
    case break (== sep) text of
        (first, []) -> [first]
        (first, _:rest) -> first : split sep rest

csvFields :: String -> Either String [String]
csvFields line = do
    (field, rest) <- readField line
    case rest of
        [] -> Right [field]
        ',':xs -> do
            others <- csvFields xs
            return (field : others)
        _ -> Left "Expected a comma after the closing quote"

-- Two quotes inside a quoted field represent one quote.
readField :: String -> Either String (String, String)
readField ('"':xs) = quoted [] xs
    where
        quoted :: String -> String -> Either String (String, String)
        quoted _ [] = Left "Unclosed quote"
        quoted acc ('"':'"':rest) = quoted ('"' : acc) rest
        quoted acc ('"':rest) = Right (reverse acc, rest)
        quoted acc (c:rest) = quoted (c : acc) rest
readField text
    | '"' `elem` field = Left "Unexpected quote"
    | otherwise = Right (field, rest)
    where
        (field, rest) = break (== ',') text

boardToCSV :: Board -> String
boardToCSV board = unlines (map taskToCSV board)

taskToCSV :: Task -> String
taskToCSV task = intercalate ","
    [ show (taskId task), quote (title task), show (status task)
    , show (priority task), date, unwords (map show (dependencies task))
    ]
    where
        date = case deadline task of
            Nothing -> ""
            Just day -> day

quote :: String -> String
quote name = "\"" ++ escape name ++ "\""
    where
        escape :: String -> String
        escape [] = []
        escape ('"':xs) = "\"\"" ++ escape xs
        escape (x:xs) = x : escape xs
