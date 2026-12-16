module Main where

import Data.Char (toLower)
import Data.Time (getZonedTime, localDay, zonedTimeToLocalTime)
import System.Directory (doesFileExist)
import System.IO (hFlush, hIsTerminalDevice, isEOF, stdout)
import System.Exit (exitSuccess)
import Domain
import Model
import Parsing
import Persistence
import Reports
import Sample (exampleBoard)

main :: IO ()
main = do
    putStrLn "Kanban Task Manager"
    putStrLn "Sample board loaded. Use 14 to load a file or 20 to start empty."
    menuLoop exampleBoard False

menu :: String
menu = unlines
    [ border
    , "|  1. View board     |  8. By priority      | 15. Save board (CSV)     |"
    , "|  2. Add task       |  9. Blocked tasks    | 16. By deadline          |"
    , "|  3. Remove task    | 10. Ready tasks      | 17. Search by title      |"
    , "|  4. Change status  | 11. Overdue tasks    | 18. Execution order      |"
    , "|  5. Edit task      | 12. Dependencies     | 19. Export summary (TXT) |"
    , "|  6. Find by ID     | 13. Statistics       | 20. New empty board      |"
    , "|  7. By status      | 14. Load board       |  0. Exit                 |"
    , border
    ]
    where
        border :: String
        border = "+--------------------+----------------------+--------------------------+"

data TaskAction = Remove | ChangeStatus | Edit | View | ViewDependencies
data FileFormat = CSV | TXT

showMenu :: Board -> Bool -> IO ()
showMenu board modified = do
    terminal <- hIsTerminalDevice stdout
    putStrLn ""
    if terminal
        then putStr ("\ESC[31m" ++ menu ++ "\ESC[0m")
        else putStr menu
    putStrLn ""
    let mark = if modified then " (unsaved changes)" else ""
    putStrLn (show (length board) ++ " tasks" ++ mark)

menuLoop :: Board -> Bool -> IO ()
menuLoop board modified = do
    showMenu board modified
    option <- prompt "Select an option: "
    case option of
        "0" -> do
            confirmed <- confirmDiscard modified
            if confirmed then putStrLn "Program ending." else again
        "2" -> case nextTaskId board of
            Nothing -> display "No free ID"
            Just tid -> do
                task <- readTask tid
                apply ("Added task #" ++ show tid) (addTask task board)
        "3" -> taskOption Remove
        "4" -> taskOption ChangeStatus
        "5" -> taskOption Edit
        "6" -> taskOption View
        "12" -> taskOption ViewDependencies
        "14" -> do
            confirmed <- confirmDiscard modified
            if confirmed then load else again
        "15" -> do
            saved <- save CSV board
            if saved then menuLoop board False else again
        "19" -> do
            _ <- save TXT board
            again
        "20" -> do
            confirmed <- confirmDiscard modified
            if confirmed then menuLoop [] False else again
        _ -> do
            showResults option board
            again
    where
        again :: IO ()
        again = menuLoop board modified

        display :: String -> IO ()
        display text = do
            putStrLn text
            again

        apply :: String -> Either String Board -> IO ()
        apply message result =
            case result of
                Left err -> display ("Error: " ++ err)
                Right updated
                    | updated == board -> display "No changes"
                    | otherwise -> do
                        putStrLn message
                        menuLoop updated True

        taskOption :: TaskAction -> IO ()
        taskOption action = do
            input <- prompt "Task ID: "
            case selectTask input board of
                Left err -> display err
                Right task -> runAction action task

        runAction :: TaskAction -> Task -> IO ()
        runAction View task = display (show task)
        runAction ViewDependencies task = display (renderDependencies (taskId task) board)
        runAction Remove task = apply "Task removed" (removeTask (taskId task) board)
        runAction ChangeStatus task = do
            state <- ask statusPrompt parseStatusChoice
            apply "Status updated" (updateTaskStatus (taskId task) state board)
        runAction Edit task = do
            edited <- editTask task
            apply "Task updated" (updateTask (taskId task) edited board)

        load :: IO ()
        load = do
            path <- prompt "File path: "
            result <- loadBoard path
            case result of
                Left err -> display ("Error: " ++ err)
                Right loaded -> do
                    putStrLn "Board loaded"
                    menuLoop loaded False

-- These options only display information.
showResults :: String -> Board -> IO ()
showResults option board =
    case option of
        "1" -> putStrLn (renderBoard board)
        "7" -> do
            state <- ask statusPrompt parseStatusChoice
            putStrLn (renderByStatus state board)
        "8" -> do
            level <- ask priorityPrompt parsePriorityChoice
            putStrLn (renderByPriority level board)
        "9" -> putStrLn (renderBlocked board)
        "10" -> putStrLn (renderReady board)
        "11" -> do
            today <- currentDate
            putStrLn (renderTasks (overdueOpenTasks today board))
        "13" -> do
            today <- currentDate
            putStrLn (renderStatistics today board)
        "16" -> do
            date <- ask deadlinePrompt readDate
            putStrLn (renderTasks (tasksByDeadline date board))
        "17" -> do
            text <- ask "Part of the title: " readTitle
            putStrLn (renderTasks (searchTitle text board))
        "18" -> do
            limit <- ask "Number of tasks (Enter for all): " readLimit
            putStrLn (renderPlan limit board)
        _ -> putStrLn "Invalid option"

selectTask :: String -> Board -> Either String Task
selectTask input board = do
    tid <- parseId input
    case findTask tid board of
        Nothing -> Left "Task not found"
        Just task -> Right task

save :: FileFormat -> Board -> IO Bool
save format board = do
    path <- prompt "File path: "
    exists <- doesFileExist path
    confirmed <- if exists then readYesNo "Overwrite this file? (y/n): " else return True
    if confirmed then writeBoard path else return False
    where
        writeBoard :: FilePath -> IO Bool
        writeBoard path = do
            result <- case format of
                CSV -> saveBoard path board
                TXT -> do
                    today <- currentDate
                    saveText path (renderReport today board ++ "\n")
            case result of
                Left err -> do
                    putStrLn ("Error: " ++ err)
                    return False
                Right () -> do
                    putStrLn ("Saved " ++ path)
                    return True

currentDate :: IO String
currentDate = do
    now <- getZonedTime
    let today = localDay (zonedTimeToLocalTime now)
    return (show today)

prompt :: String -> IO String
prompt message = do
    putStr message
    hFlush stdout
    end <- isEOF
    if end then do
        putStrLn "\nEnd of input. Unsaved changes may be lost."
        exitSuccess
    else do
        input <- getLine
        putStrLn ""
        return input

-- Keep asking the same question until the input can be parsed.
ask :: String -> (String -> Either String a) -> IO a
ask message parse = do
    input <- prompt message
    case parse input of
        Left err -> do
            putStrLn err
            ask message parse
        Right value -> return value

statusPrompt, priorityPrompt, deadlinePrompt, dependenciesPrompt :: String
statusPrompt = "Status (1 Todo, 2 Doing, 3 Done): "
priorityPrompt = "Priority (1 Low, 2 Medium, 3 High): "
deadlinePrompt = "Deadline (YYYY-MM-DD or n for none): "
dependenciesPrompt = "Dependency IDs (separated by spaces or n for none): "

parseStatusChoice :: String -> Either String Status
parseStatusChoice "1" = Right Todo
parseStatusChoice "2" = Right Doing
parseStatusChoice "3" = Right Done
parseStatusChoice _ = Left "Invalid status"

parsePriorityChoice :: String -> Either String Priority
parsePriorityChoice "1" = Right Low
parsePriorityChoice "2" = Right Medium
parsePriorityChoice "3" = Right High
parsePriorityChoice _ = Left "Invalid priority"

readTitle :: String -> Either String String
readTitle name
    | validTitle name = Right name
    | otherwise = Left "Invalid title"

readDate :: String -> Either String (Maybe String)
readDate "n" = Right Nothing
readDate text = parseDeadline text

readLimit :: String -> Either String (Maybe Int)
readLimit "" = Right Nothing
readLimit text =
    case parseId text of
        Left _ -> Left "Expected a positive number"
        Right n -> Right (Just n)

readTask :: TaskId -> IO Task
readTask tid = do
    name <- ask "Title: " readTitle
    level <- ask priorityPrompt parsePriorityChoice
    date <- ask deadlinePrompt readDate
    deps <- ask dependenciesPrompt (parseDependencyInput [])
    return (Task tid name Todo level date deps)

editTask :: Task -> IO Task
editTask task = do
    print task
    putStrLn "Press Enter to keep a field. To change dependencies, enter the new list."
    name <- askEdit "Title: " (title task) readTitle
    level <- askEdit priorityPrompt (priority task) parsePriorityChoice
    date <- askEdit deadlinePrompt (deadline task) readDate
    deps <- ask dependenciesPrompt (parseDependencyInput (dependencies task))
    return task { title = name, priority = level, deadline = date, dependencies = deps }

askEdit :: String -> a -> (String -> Either String a) -> IO a
askEdit message old parse =
    ask message (\input -> if null input then Right old else parse input)

confirmDiscard :: Bool -> IO Bool
confirmDiscard False = return True
confirmDiscard True = readYesNo "Discard unsaved changes? (y/n): "

readYesNo :: String -> IO Bool
readYesNo message = ask message parseAnswer
    where
        parseAnswer :: String -> Either String Bool
        parseAnswer answer =
            case map toLower answer of
                "y" -> Right True
                "n" -> Right False
                _ -> Left "Please enter y or n"
