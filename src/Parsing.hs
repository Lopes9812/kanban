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
    | not (all isDigit text) = invalid
    | otherwise =
        case readMaybe text :: Maybe Integer of
            Nothing -> invalid
            Just n
                | n <= 0 || n > toInteger (maxBound :: TaskId) -> invalid
                | otherwise -> Right (fromInteger n)
    where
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
    fields <- case dropWhile isDigit line of
        '|':_ -> demoFields line
        _ -> csvFields line
    parseFields fields

parseFields :: [String] -> Either String Task
parseFields [number, name, state, level, date, ids] = do
    tid <- parseId number
    if not (validTitle name) then Left "Invalid task title" else do
        taskStatus <- parseStatus state
        taskPriority <- parsePriority level
        due <- parseDeadline date
        deps <- parseDependencies ids
        return (Task tid name taskStatus taskPriority due deps)
parseFields _ = Left "Expected six fields"

-- The original demo uses pipes between fields and commas between IDs.
demoFields :: String -> Either String [String]
demoFields line =
    case split '|' line of
        [number, name, state, level, date, ids]
            | null ids -> Right [number, name, state, level, date, ""]
            | any (all isSpace) parts -> Left "Empty dependency ID"
            | otherwise -> Right [number, name, state, level, date, unwords parts]
            where
                parts = split ',' ids
        _ -> Left "Expected six fields"
    where
        split :: Char -> String -> [String]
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
            , show (priority task), date
            , unwords (map show (dependencies task))
            ]
            where
                date = case deadline task of
                    Nothing -> ""
                    Just day -> day

        quote :: String -> String
        quote name = "\"" ++ concatMap escape name ++ "\""

        escape :: Char -> String
        escape '"' = "\"\""
        escape c = [c]
