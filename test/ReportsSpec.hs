module Main where

import Control.Monad (when)
import Data.List (isInfixOf)
import System.Exit (exitFailure)

import Model
import Reports
import Sample

-- Test helpers

data TestResult = TestResult
    { testName :: String
    , passed   :: Bool
    , details  :: String
    }

-- Compares the expected text with the real text, line by line when it fails
assertText :: String -> String -> String -> TestResult
assertText name expected actual =
    TestResult name (expected == actual)
        ("expected:\n" ++ expected ++ "\nbut got:\n" ++ actual)

assertTrue :: String -> Bool -> TestResult
assertTrue name condition = TestResult name condition "the condition is false"

-- Data used by the tests

today :: String
today = "2026-11-16"

-- Depends on task 99, which does not exist
boardWithMissingDependency :: Board
boardWithMissingDependency = [task7 { dependencies = [99] }]

-- Every task is Done
doneBoard :: Board
doneBoard = [task1, task2]

-- Every render function applied to the example board, to check the format
-- that all of them share
allRenders :: [(String, String)]
allRenders =
    [ ("renderBoard", renderBoard exampleBoard)
    , ("renderByStatus", renderByStatus Doing exampleBoard)
    , ("renderByPriority", renderByPriority High exampleBoard)
    , ("renderByStatusAndPriority", renderByStatusAndPriority Done High exampleBoard)
    , ("renderReady", renderReady exampleBoard)
    , ("renderBlocked", renderBlocked exampleBoard)
    , ("renderOverdue", renderOverdue today exampleBoard)
    , ("renderDependencies", renderDependencies 6 exampleBoard)
    , ("renderDependencyTree", renderDependencyTree expectedTree)
    , ("renderStatistics", renderStatistics today exampleBoard)
    , ("renderPlan", renderPlan Nothing exampleBoard)
    , ("renderReport", renderReport today exampleBoard)
    ]

-- Tasks

taskTests :: [TestResult]
taskTests =
    [ assertText "renders a task with a deadline and dependencies"
        "#6 Review the project (Todo, Medium), due 2026-11-20, depends on: 4, 5"
        (renderTask task6)
    , assertText "renders a task without a deadline"
        "#5 Prepare the documentation (Doing, Low), no deadline, depends on: 1"
        (renderTask task5)
    , assertText "renders a task without dependencies (edge case)"
        "#1 Plan the project (Done, High), due 2026-11-10, depends on: none"
        (renderTask task1)
    , assertText "renders a task with neither deadline nor dependencies (edge case)"
        "#7 Create tests (Todo, Medium), no deadline, depends on: none"
        (renderTask task7)
    , assertText "renders a list of tasks, one per line"
        (  "#1 Plan the project (Done, High), due 2026-11-10, depends on: none\n"
        ++ "#2 Model the data (Done, High), due 2026-11-12, depends on: 1")
        (renderTasks [task1, task2])
    , assertText "renders an empty list (edge case)" "(none)" (renderTasks [])
    ]

-- The board and filtered views

boardTests :: [TestResult]
boardTests =
    [ assertText "groups the board by Todo, Doing and Done"
        (  "Todo (2)\n"
        ++ "  #4 Test the features (Todo, Medium), due 2026-11-18, depends on: 3\n"
        ++ "  #6 Review the project (Todo, Medium), due 2026-11-20, depends on: 4, 5\n"
        ++ "\n"
        ++ "Doing (2)\n"
        ++ "  #3 Implement the features (Doing, High), due 2026-11-15, depends on: 2\n"
        ++ "  #5 Prepare the documentation (Doing, Low), no deadline, depends on: 1\n"
        ++ "\n"
        ++ "Done (2)\n"
        ++ "  #1 Plan the project (Done, High), due 2026-11-10, depends on: none\n"
        ++ "  #2 Model the data (Done, High), due 2026-11-12, depends on: 1")
        (renderBoard exampleBoard)
    , assertText "shows every group even when the board is empty (edge case)"
        "Todo (0)\n  (none)\n\nDoing (0)\n  (none)\n\nDone (0)\n  (none)"
        (renderBoard [])
    , assertText "shows an empty group when no task has that status (edge case)"
        (  "Todo (0)\n  (none)\n\n"
        ++ "Doing (0)\n  (none)\n\n"
        ++ "Done (2)\n"
        ++ "  #1 Plan the project (Done, High), due 2026-11-10, depends on: none\n"
        ++ "  #2 Model the data (Done, High), due 2026-11-12, depends on: 1")
        (renderBoard doneBoard)
    ]

filterTests :: [TestResult]
filterTests =
    [ assertText "filters by status"
        (  "Status Doing (2)\n"
        ++ "  #3 Implement the features (Doing, High), due 2026-11-15, depends on: 2\n"
        ++ "  #5 Prepare the documentation (Doing, Low), no deadline, depends on: 1")
        (renderByStatus Doing exampleBoard)
    , assertText "filters by priority"
        (  "Priority High (3)\n"
        ++ "  #1 Plan the project (Done, High), due 2026-11-10, depends on: none\n"
        ++ "  #2 Model the data (Done, High), due 2026-11-12, depends on: 1\n"
        ++ "  #3 Implement the features (Doing, High), due 2026-11-15, depends on: 2")
        (renderByPriority High exampleBoard)
    , assertText "filters by status and priority"
        (  "Status Done, priority High (2)\n"
        ++ "  #1 Plan the project (Done, High), due 2026-11-10, depends on: none\n"
        ++ "  #2 Model the data (Done, High), due 2026-11-12, depends on: 1")
        (renderByStatusAndPriority Done High exampleBoard)
    , assertText "status and priority with no match (edge case)"
        "Status Todo, priority High (0)\n  (none)"
        (renderByStatusAndPriority Todo High exampleBoard)
    , assertText "filter on an empty board (edge case)"
        "Priority Low (0)\n  (none)"
        (renderByPriority Low [])
    ]

-- Ready, blocked and overdue tasks

readyBlockedTests :: [TestResult]
readyBlockedTests =
    [ assertText "lists the ready tasks"
        (  "Ready tasks (2)\n"
        ++ "  #3 Implement the features (Doing, High), due 2026-11-15, depends on: 2\n"
        ++ "  #5 Prepare the documentation (Doing, Low), no deadline, depends on: 1")
        (renderReady exampleBoard)
    , assertText "lists the blocked tasks"
        (  "Blocked tasks (2)\n"
        ++ "  #4 Test the features (Todo, Medium), due 2026-11-18, depends on: 3\n"
        ++ "  #6 Review the project (Todo, Medium), due 2026-11-20, depends on: 4, 5")
        (renderBlocked exampleBoard)
    , assertText "no ready tasks when everything is Done (edge case)"
        "Ready tasks (0)\n  (none)"
        (renderReady doneBoard)
    , assertText "no blocked tasks on an empty board (edge case)"
        "Blocked tasks (0)\n  (none)"
        (renderBlocked [])
    ]

overdueTests :: [TestResult]
overdueTests =
    [ assertText "separates open overdue tasks from Done tasks past their deadline"
        (  "Overdue tasks (open and past their deadline) (1)\n"
        ++ "  #3 Implement the features (Doing, High), due 2026-11-15, depends on: 2\n"
        ++ "\n"
        ++ "Past their deadline but already Done (2)\n"
        ++ "  #1 Plan the project (Done, High), due 2026-11-10, depends on: none\n"
        ++ "  #2 Model the data (Done, High), due 2026-11-12, depends on: 1")
        (renderOverdue today exampleBoard)
    , assertText "nothing is overdue before every deadline (edge case)"
        (  "Overdue tasks (open and past their deadline) (0)\n  (none)\n\n"
        ++ "Past their deadline but already Done (0)\n  (none)")
        (renderOverdue "2026-01-01" exampleBoard)
    , assertText "a task due on the given date is not overdue (edge case)"
        (  "Overdue tasks (open and past their deadline) (0)\n  (none)\n\n"
        ++ "Past their deadline but already Done (1)\n"
        ++ "  #1 Plan the project (Done, High), due 2026-11-10, depends on: none")
        (renderOverdue "2026-11-12" exampleBoard)
    , assertText "tasks without a deadline are never overdue (edge case)"
        (  "Overdue tasks (open and past their deadline) (0)\n  (none)\n\n"
        ++ "Past their deadline but already Done (0)\n  (none)")
        (renderOverdue "2099-01-01" [task7])
    ]

-- Dependencies

dependencyTests :: [TestResult]
dependencyTests =
    [ assertText "renders direct, transitive dependencies and the tree of task 6"
        (  "Dependencies of #6 Review the project\n"
        ++ "Direct dependencies:\n"
        ++ "  #4 Test the features\n"
        ++ "  #5 Prepare the documentation\n"
        ++ "Transitive dependencies:\n"
        ++ "  #1 Plan the project\n"
        ++ "  #2 Model the data\n"
        ++ "  #3 Implement the features\n"
        ++ "  #4 Test the features\n"
        ++ "  #5 Prepare the documentation\n"
        ++ "Dependency tree (depth 5):\n"
        ++ "  #6 Review the project [Todo]\n"
        ++ "    #4 Test the features [Todo]\n"
        ++ "      #3 Implement the features [Doing]\n"
        ++ "        #2 Model the data [Done]\n"
        ++ "          #1 Plan the project [Done]\n"
        ++ "    #5 Prepare the documentation [Doing]\n"
        ++ "      #1 Plan the project [Done]")
        (renderDependencies 6 exampleBoard)
    , assertText "a task without dependencies (edge case)"
        (  "Dependencies of #1 Plan the project\n"
        ++ "Direct dependencies:\n"
        ++ "  (none)\n"
        ++ "Transitive dependencies:\n"
        ++ "  (none)\n"
        ++ "Dependency tree (depth 1):\n"
        ++ "  #1 Plan the project [Done]")
        (renderDependencies 1 exampleBoard)
    , assertTrue "a board with many overlapping paths has a bounded preview"
        (drop 201 preview == ["  ..."])
    , assertText "an unknown task (error case)"
        "Task 99 not found"
        (renderDependencies 99 exampleBoard)
    , assertText "circular dependencies have no tree (error case)"
        (  "Dependencies of #10 Cyclic task\n"
        ++ "Direct dependencies:\n"
        ++ "  #1 Duplicate task\n"
        ++ "Transitive dependencies:\n"
        ++ "  #1 Duplicate task\n"
        ++ "Dependency tree unavailable: the dependencies are circular or incomplete")
        (renderDependencies 10 boardWithCycle)
    , assertText "a missing dependency is marked as missing (error case)"
        (  "Dependencies of #7 Create tests\n"
        ++ "Direct dependencies:\n"
        ++ "  #99 (missing)\n"
        ++ "Transitive dependencies:\n"
        ++ "  #99 (missing)\n"
        ++ "Dependency tree unavailable: the dependencies are circular or incomplete")
        (renderDependencies 7 boardWithMissingDependency)
    ]
    where
        -- The header is followed by 200 tree lines and the final ellipsis.
        header = "Dependency tree (first 200 lines):"
        preview = dropWhile (/= header) (lines (renderDependencies 100 (sharedBoard 100)))

treeTests :: [TestResult]
treeTests =
    [ assertText "indents each level of the tree"
        (  "#4 Test the features [Todo]\n"
        ++ "  #3 Implement the features [Doing]\n"
        ++ "    #2 Model the data [Done]\n"
        ++ "      #1 Plan the project [Done]")
        (renderDependencyTree expectedTree)
    , assertText "a tree with one task (edge case)"
        "#7 Create tests [Todo]"
        (renderDependencyTree (Node task7 []))
    , assertText "a task that appears in two branches is shown in both"
        (  "#6 Review the project [Todo]\n"
        ++ "  #5 Prepare the documentation [Doing]\n"
        ++ "    #1 Plan the project [Done]\n"
        ++ "  #2 Model the data [Done]\n"
        ++ "    #1 Plan the project [Done]")
        (renderDependencyTree (Node task6
            [ Node task5 [ Node task1 [] ]
            , Node task2 [ Node task1 [] ] ]))
    ]

-- Statistics

statisticsTests :: [TestResult]
statisticsTests =
    [ assertText "statistics of the example board"
        (  "Tasks: 6\n"
        ++ "By status: Todo 2, Doing 2, Done 2\n"
        ++ "By priority: High 3, Medium 2, Low 1\n"
        ++ "Completion: 33.3% (2 of 6 done)\n"
        ++ "Ready: 2, blocked: 2, overdue (open): 1")
        (renderStatistics today exampleBoard)
    , assertText "statistics of an empty board (edge case)"
        (  "Tasks: 0\n"
        ++ "By status: Todo 0, Doing 0, Done 0\n"
        ++ "By priority: High 0, Medium 0, Low 0\n"
        ++ "Completion: 0.0% (0 of 0 done)\n"
        ++ "Ready: 0, blocked: 0, overdue (open): 0")
        (renderStatistics today [])
    , assertText "statistics when every task is Done (edge case)"
        (  "Tasks: 2\n"
        ++ "By status: Todo 0, Doing 0, Done 2\n"
        ++ "By priority: High 2, Medium 0, Low 0\n"
        ++ "Completion: 100.0% (2 of 2 done)\n"
        ++ "Ready: 0, blocked: 0, overdue (open): 0")
        (renderStatistics today doneBoard)
    , assertText "the date changes the number of overdue tasks"
        (  "Tasks: 6\n"
        ++ "By status: Todo 2, Doing 2, Done 2\n"
        ++ "By priority: High 3, Medium 2, Low 1\n"
        ++ "Completion: 33.3% (2 of 6 done)\n"
        ++ "Ready: 2, blocked: 2, overdue (open): 0")
        (renderStatistics "2026-01-01" exampleBoard)
    ]

-- Properties shared by all the render functions

formatTests :: [TestResult]
formatTests =
    map noTrailingNewline allRenders
    where
        -- putStrLn adds the newline, so the text must not end with one
        noTrailingNewline :: (String, String) -> TestResult
        noTrailingNewline (name, text) =
            assertTrue (name ++ " does not end with a newline")
                (not (null text) && last text /= '\n')

-- Plan and summary

planTests :: [TestResult]
planTests =
    [ assertText "preview keeps the first two tasks"
        ("Ready now (2)\n"
         ++ "  #3 Implement the features (Doing, High), due 2026-11-15, depends on: 2\n"
         ++ "  #5 Prepare the documentation (Doing, Low), no deadline, depends on: 1\n\n"
         ++ "After dependencies (0)\n  (none)")
        (renderPlan (Just 2) exampleBoard)
    , assertText "a limit can include the first task from the next group"
        ("Ready now (2)\n"
         ++ "  #3 Implement the features (Doing, High), due 2026-11-15, depends on: 2\n"
         ++ "  #5 Prepare the documentation (Doing, Low), no deadline, depends on: 1\n\n"
         ++ "After dependencies (1)\n"
         ++ "  #4 Test the features (Todo, Medium), due 2026-11-18, depends on: 3")
        (renderPlan (Just 3) exampleBoard)
    , assertText "display an empty plan when everything is done"
        "Ready now (0)\n  (none)\n\nAfter dependencies (0)\n  (none)"
        (renderPlan Nothing doneBoard)
    , assertText "a cycle cannot be presented as an execution order"
        "Error: Board contains a dependency cycle" (renderPlan Nothing boardWithCycle)
    , assertTrue "summary includes the date, board, statistics, plan and deadlines"
        (all (`isInfixOf` summary)
            ["Kanban board - 2026-11-16", "Todo (2)", "Completion: 33.3%", "Ready now (2)",
             "After dependencies (2)", "Overdue tasks (open and past their deadline) (1)"])
    ]
    where
        summary = renderReport today exampleBoard

suites :: [(String, [TestResult])]
suites =
    [ ("Tasks", taskTests)
    , ("Board", boardTests)
    , ("Filters", filterTests)
    , ("Ready and blocked tasks", readyBlockedTests)
    , ("Overdue tasks", overdueTests)
    , ("Dependencies", dependencyTests)
    , ("Dependency tree", treeTests)
    , ("Statistics", statisticsTests)
    , ("Format", formatTests)
    , ("Plan and summary", planTests)
    ]

printResult :: TestResult -> IO ()
printResult result
    | passed result = putStrLn ("  [PASS] " ++ testName result)
    | otherwise = do
        putStrLn ("  [FAIL] " ++ testName result)
        putStrLn (details result)

printSuite :: (String, [TestResult]) -> IO ()
printSuite (name, results) = do
    putStrLn name
    mapM_ printResult results

main :: IO ()
main = do
    putStrLn "Running Reports tests..."
    putStrLn ""
    mapM_ printSuite suites
    let results = concatMap snd suites
        failures = length (filter (not . passed) results)
    putStrLn ""
    putStrLn (show (length results - failures) ++ " passed, "
              ++ show failures ++ " failed")
    when (failures > 0) exitFailure
