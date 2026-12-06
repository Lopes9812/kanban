module Main where

import Model
import Domain
import Sample
import Data.List (intercalate)
import Text.Printf (printf)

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
