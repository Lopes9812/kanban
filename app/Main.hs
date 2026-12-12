module Main where

import Model
import Domain
import Sample
import Dependencies
import Persistence
import Reports
import Data.List (intercalate)
import Text.Printf (printf)
import Text.Read (readMaybe)
import Data.Time (getCurrentTime, utctDay, parseTimeM, defaultTimeLocale, Day)
import Data.Char (isSpace)
import Control.Exception (catch, IOException, throwIO)
import System.IO.Error (isEOFError)
import System.IO (hSetBuffering, stdout, BufferMode(NoBuffering))

demoDate :: String
demoDate = "2026-11-16"

showOutcome :: Either String Board -> String
showOutcome (Left err) = "Error: " ++ err
showOutcome (Right board) = "OK, the board now has " ++ show (length board) ++ " tasks"

showValidation :: Either String () -> String
showValidation (Left err) = "Invalid board: " ++ err
showValidation (Right ()) = "Valid board"

showTitles :: [Task] -> String
showTitles [] = "none"
showTitles tasks = intercalate ", " (map title tasks)

main :: IO ()
main = do
    hSetBuffering stdout NoBuffering

    putStrLn "Kanban Task Manager"
    putStrLn "Functional Programming Project"
    putStrLn ""

    putStrLn "Tasks in progress:"
    mapM_ print (tasksByStatus Doing exampleBoard)

    putStrLn ""
    putStrLn "Task with ID 6:"
    case findTask 6 exampleBoard of
        Just task -> print task
        Nothing -> putStrLn "Task not found."

    putStrLn ""
    putStrLn "Transitive dependencies of task 6:"
    print (transitiveDependencies 6 exampleBoard)
    putStrLn "Depth of the dependency tree for task 6:"
    case buildDependencyTree 6 exampleBoard of
        Nothing -> putStrLn "Cannot build the dependency tree."
        Just tree -> print (treeDepth tree)

    putStrLn ""
    putStrLn "Does the example board contain a dependency cycle?"
    putStrLn (if hasCycle exampleBoard then "Yes" else "No")

    putStrLn ""
    putStrLn "=== Phase 2: domain operations with error handling ==="
    putStrLn "Each example starts with the original board."
    putStrLn ""
    putStrLn "Add task 7 (valid):"
    putStrLn ("  " ++ showOutcome (addTask task7 exampleBoard))
    putStrLn "Add task 1 again (duplicate ID):"
    putStrLn ("  " ++ showOutcome (addTask task1 exampleBoard))
    putStrLn "Add a task that depends on task 99 (does not exist):"
    putStrLn ("  " ++ showOutcome (addTask (task7 { dependencies = [99] }) exampleBoard))
    putStrLn "Add a task that depends on itself:"
    putStrLn ("  " ++ showOutcome (addTask (task7 { dependencies = [7] }) exampleBoard))
    putStrLn "Add task 7 as Done while it depends on unfinished task 4:"
    let finished = task7 { status = Done, dependencies = [4] }
    putStrLn ("  " ++ showOutcome (addTask finished exampleBoard))

    putStrLn ""
    putStrLn "Remove task 6 (nobody depends on it):"
    putStrLn ("  " ++ showOutcome (removeTask 6 exampleBoard))
    putStrLn "Remove task 1 (tasks 2 and 5 depend on it):"
    putStrLn ("  " ++ showOutcome (removeTask 1 exampleBoard))

    putStrLn ""
    putStrLn "Mark task 3 as Done (its dependency is Done):"
    putStrLn ("  " ++ showOutcome (updateTaskStatus 3 Done exampleBoard))
    putStrLn "Mark task 4 as Done (task 3 is not Done yet):"
    putStrLn ("  " ++ showOutcome (updateTaskStatus 4 Done exampleBoard))
    putStrLn "Reopen task 1 while task 2 is Done:"
    putStrLn ("  " ++ showOutcome (updateTaskStatus 1 Todo exampleBoard))
    putStrLn "Reopen task 2 first, then task 1:"
    let reopened = updateTaskStatus 2 Doing exampleBoard >>= updateTaskStatus 1 Todo
    case reopened of
        Left err -> putStrLn ("  Error: " ++ err)
        Right board -> putStrLn ("  Tasks still Done: " ++ showTitles (tasksByStatus Done board))

    putStrLn ""
    putStrLn "Validation:"
    putStrLn ("  Example board: " ++ showValidation (validateBoard exampleBoard))
    putStrLn ("  Board with a cycle: " ++ showValidation (validateBoard boardWithCycle))

    putStrLn ""
    putStrLn ("=== Phase 2: queries (date: " ++ demoDate ++ ") ===")
    putStrLn ""
    putStrLn ("Blocked tasks: " ++ showTitles (blockedTasks exampleBoard))
    putStrLn ("Ready tasks:   " ++ showTitles (readyTasks exampleBoard))
    putStrLn ("Past deadline (including Done): " ++ showTitles (overdueTasks demoDate exampleBoard))

    putStrLn ""
    putStrLn "=== Phase 2: statistics ==="
    putStrLn ""
    putStrLn ("High priority tasks:   " ++ show (countByPriority High exampleBoard))
    putStrLn ("Medium priority tasks: " ++ show (countByPriority Medium exampleBoard))
    putStrLn ("Low priority tasks:    " ++ show (countByPriority Low exampleBoard))
    printf "Completion rate: %.1f%%\n" (completionRate exampleBoard)

    putStrLn ""
    putStrLn "=== Phase 2: pipelines ==="
    putStrLn ""
    putStrLn ("IDs of ready High priority tasks: " ++ show (readyHighPriority exampleBoard))
    putStrLn ("Overdue High priority tasks not Done: "
              ++ show (countOverdueByPriority demoDate High exampleBoard))
    putStrLn ("Titles of blocked tasks by priority: "
              ++ show (blockedTasksByPriority exampleBoard))

    catch (menuLoop exampleBoard False) handleEOF

menuLoop :: Board -> Bool -> IO ()
-- menuLoop board modified: board has not changed or an error occurred
-- menuLoop newBoard True: board was altered successfully
-- menuLoop newBoard False: board was loaded successfully
-- menuLoop board False: board was saved successfully

menuLoop board modified = do
    let menuText = unlines [
            "",
            "====================================",
            "        KANBAN TASK MANAGER",
            "====================================",
            "",
            "  1. View board",
            "  2. Add task",
            "  3. Remove task",
            "  4. Update task status",
            "  5. Edit task",
            "  6. Find task",
            "  7. Filter tasks by status",
            "  8. Filter tasks by priority",
            "  9. View blocked tasks",
            " 10. View ready tasks",
            " 11. View overdue tasks",
            " 12. View task dependencies",
            " 13. View statistics",
            " 14. Load board",
            " 15. Save board",
            "",
            "  0. Exit",
            "",
            "===================================="
            ]

    putStr menuText
    putStr "Select an option: "

    option <- getLine

    case option of
        "0" -> do
            confirmed <- confirmDiscard modified

            if confirmed
                then putStrLn "Program ending."
                else menuLoop board modified

        "1" -> do
            putStrLn (renderBoard board)
            menuLoop board modified

        "2" -> do
            newtitle <- readTitle
            newprio <- readPriority
            newdeadline <- readDeadline
            newdeps <- readDeps

            let newtask = Task {
                taskId = newid,
                title = newtitle,
                status = Todo,
                priority = newprio,
                deadline = newdeadline,
                dependencies = newdeps
            }

            case addTask newtask board of
                Left err -> do
                    putStrLn err
                    menuLoop board modified

                Right newBoard -> do
                    putStrln "Task added successfully!"
                    menuLoop newBoard True

        "3" -> do
            putStr "Enter the task's ID: "
            input <- getLine

            case readMaybe input of
                Nothing -> do
                    putStrLn "Invalid ID"
                    menuLoop board modified

                Just tid -> do
                    case removeTask tid board of
                        Left err -> do
                            putStrLn err
                            menuLoop board modified
                        
                        Right newBoard -> do
                            putStrLn "Task removed successfully!"
                            menuLoop newBoard True

        "4" -> do
            putStr "Enter the task's ID: "
            input <- getLine

            case readMaybe input of
                Nothing -> do
                    putStrLn "Invalid ID"
                    menuLoop board modified

                Just tid -> do
                    newstatus <- readStatus

                    case updateTaskStatus tid newstatus board of
                        Left err -> do
                            putStrLn err
                            menuLoop board modified

                        Right newBoard -> do
                            putStrLn "Task status updated successfully!"
                            menuLoop newBoard True

        "5" -> do
            putStr "Enter task's ID: "
            input <- getLine

            case readMaybe input of
                Nothing -> do
                    putStrLn "Invalid task ID"
                    menuLoop board modified

                Just tid -> do
                    case findTask tid board of
                        Nothing -> do
                            putStrLn "Task not found"
                            menuLoop board modified

                        Just task -> do
                            putStrLn "\nCurrent task:"
                            print task

                            newtitle <- readNewTitle (title task)

                            putStrLn ("Current priority: " ++ show (priority task))
                            changePriority <- readYesNo "Change priority? (y/n): "
                            newprio <- if changePriority
                                       then readPriority
                                       else return (priority task)

                            putStrLn ("Current deadline: " ++ show (deadline task))
                            changeDeadline <- readYesNo "Change deadline? (y/n): "
                            newdeadline <- if changeDeadline
                                           then readDeadline
                                           else return (deadline task)

                            putStrLn ("Current dependencies: " ++ show (dependencies task))
                            changeDeps <- readYesNo "Change dependencies? (y/n): "
                            newdeps <- if changeDeps
                                       then readDeps
                                       else return (dependencies task)

                            let updatedTask = task {
                                title = newtitle,
                                priority = newprio,
                                deadline = newdeadline,
                                dependencies = newdeps
                            }

                            case updateTask tid updatedTask board of
                                Left err -> do
                                    putStrLn err
                                    menuLoop board modified

                                Right newBoard -> do
                                    putStrLn "Task updated successfully!"
                                    menuLoop newBoard True

        "6" -> do
            putStr "Enter task ID: "
            input <- getLine

            case readMaybe input of
                Nothing -> do
                    putStrLn "Invalid task ID"
                    menuLoop board modified

                Just tid -> do
                    case findTask tid board of
                        Nothing -> putStrLn "Task not found"

                        Just task -> print task

                    menuLoop board modified

        "7" -> do
            selectedStatus <- readStatus
            let filteredTasks = tasksByStatus selectedStatus board

            if null filteredTasks
                then putStrLn "No tasks found"
                else putStrLn (renderTasks filteredTasks)

            menuLoop board modified

        
        "8" -> do
            selectedPriority <- readPriority
            let filteredTasks = tasksByPriority selectedPriority board

            if null filteredTasks
                then putStrLn "No tasks found"
                else putStrLn (renderTasks filteredTasks)

            menuLoop board modified

        "9" -> do
            let blocked = blockedTasks board

            if null blocked
                then putStrLn "No blocked tasks"
                else putStrLn (renderTasks blocked)

            menuLoop board modified

        "10" -> do
            let ready = readyTasks board

            if null ready
                then putStrLn "No ready tasks"
                else putStrLn (renderTasks ready)

            menuLoop board modified

        "11" -> do
            now <- getCurrentTime
            let today = show (utctDay now)

            let overdue = filter (\task -> status task /= Done)
                                 (overdueTasks today board)

            if null overdue
                then putStrLn "No overdue tasks"
                else putStrLn (renderTasks overdue)

            menuLoop board modified

        "12" -> do
            putStr "Enter task ID: "
            input <- getLine

            case readMaybe input of
                Nothing -> do
                    putStrLn "Invalid task ID"
                    menuLoop board modified

                Just tid -> do
                    case findTask tid board of
                        Nothing -> putStrLn "Task not found"

                        Just task -> do
                            putStrLn "Direct dependencies:"
                            print (dependencies task)

                            putStrLn "Transitive dependencies:"
                            print (transitiveDependencies tid board)

                            putStrLn "Dependency tree:"
                            case buildDependencyTree tid board of
                                Nothing -> putStrLn "Could not build dependency tree!"

                                Just tree -> do
                                    putStrLn (renderDependencyTree tree)
                                    putStrLn ("Tree depth: " ++ show (treeDepth tree))

                    menuLoop board modified

        "13" -> do
            now <- getCurrentTime
            let today = show (utctDay now)

            putStrLn (renderStatistics today board)

            menuLoop board modified

        "14" -> do
            confirmed <- confirmDiscard modified

            if confirmed
                then do
                    putStr "Enter file path: "
                    path <- getLine

                    result <- loadBoard path

                    case result of
                        Left err -> do
                            putStrLn err
                            menuLoop board modified

                        Right newBoard -> do
                            putStrLn "Board loaded successfully!"
                            menuLoop newBoard False

                else menuLoop board modified

        "15" -> do
            putStr "Enter file path: "
            path <- getLine

            result <- saveBoard path board

            case result of
                Left err -> do
                    putStrLn err
                    menuLoop board modified

                Right () -> do
                    putStrLn "Board saved successfully!"
                    menuLoop board False

        _ -> do
            putStrLn "Invalid option"
            menuLoop board modified


-- Functions to aid with menuLoop
readTitle :: IO String
readTitle = do
    putStr "Title: "
    newtitle <- getLine

    if all isSpace newtitle
        then do
            putStrLn "Invalid title!"
            readTitle
        else return newtitle

readPriority :: IO Priority
readPriority = do
    putStr "Select priority:\n1. Low\n2. Medium\n3. High\nChoose one: "
    op <- getLine

    case op of
        "1" -> return Low
        "2" -> return Medium
        "3" -> return High
        _ -> do
            putStrLn "Invalid option"
            readPriority

readStatus :: IO Status
readStatus = do
    putStr "Select status:\n1. Todo\n2. Doing\n3. Done\nChoose one: "
    op <- getLine

    case op of
        "1" -> return Todo
        "2" -> return Doing
        "3" -> return Done
        _ -> do
            putStrLn "Invalid option"
            readStatus

readDeadline :: IO (Maybe String)
readDeadline = do
    putStr "Deadline (YYYY-MM-DD or write 'n' to not add a deadline): "
    date <- getLine

    case date of
        "n" -> return Nothing
        "" -> return Nothing

        _ -> case parseTimeM True defaultTimeLocale "%Y-%m-%d" date :: Maybe Day of
            Just validDate -> return (Just (show validDate))

            Nothing -> do
                putStrLn "Invalid date"
                readDeadline

readDeps :: IO [TaskId]
readDeps = do
    putStr "Dependencies (IDs separated by spaces or 'n' for none): "
    deps <- getLine

    case deps of
        "n" -> return []
        ""  -> return []

        _ -> case traverse readMaybe (words deps) of
            Just ids -> return ids

            Nothing -> do
                putStrLn "Invalid dependencies"
                readDeps

readNewTitle :: String -> IO String
readNewTitle currentTitle = do
    putStr "New title (press Enter to keep current): "
    inputTitle <- getLine

    if null inputTitle
        then return currentTitle
        else if all isSpace inputTitle
            then do
                putStrLn "Invalid title!"
                readNewTitle currentTitle
            else return inputTitle

confirmDiscard :: Bool -> IO Bool
confirmDiscard modified =
    if modified
        then readYesNo "You have unsaved changes. Continue anyway? (y/n): "
        else return True

readYesNo :: String -> IO Bool
readYesNo message = do
    putStr message
    op <- getLine

    case op of
        "y" -> return True
        "Y" -> return True
        "n" -> return False
        "N" -> return False
        _ -> do
            putStrLn "Invalid option"
            readYesNo message

handleEOF :: IOException -> IO ()
handleEOF err =
    if isEOFError err
        then putStrLn "\nEnd of input. Unsaved changes may be lost. Goodbye!"
        else throwIO err