module Main where

import Domain
import Model
import Sample
import Control.Monad (when)
import Data.List (sort)
import Data.Maybe (isJust)
import System.Exit (exitFailure)

data TestResult = TestResult
    { testName :: String
    , passed   :: Bool
    , details  :: String
    }

assertEqual :: (Eq a, Show a) => String -> a -> a -> TestResult
assertEqual name expected actual =
    TestResult name (expected == actual)
        ("expected " ++ show expected ++ " but got " ++ show actual)

assertApprox :: String -> Float -> Float -> TestResult
assertApprox name expected actual =
    TestResult name (abs (expected - actual) < 0.01)
        ("expected about " ++ show expected ++ " but got " ++ show actual)

assertError :: (Eq a, Show a) => String -> String -> Either String a -> TestResult
assertError name message = assertEqual name (Left message)

taskWithMissingDependency :: Task
taskWithMissingDependency = task7 { dependencies = [99] }

taskDependingOnItself :: Task
taskDependingOnItself = task7 { dependencies = [7] }

boardWaitingForTask21 :: Board
boardWaitingForTask21 = [ task7 { taskId = 20, dependencies = [21] } ]

taskClosingCycle :: Task
taskClosingCycle = task7 { taskId = 21, dependencies = [20] }

boardWithTask3Done :: Board
boardWithTask3Done =
    [ task1, task2, task3 { status = Done }, task4, task5, task6 ]

-- Each task depends on the previous two when they exist. Many paths share
-- the same tasks, so visiting every path separately becomes expensive.
sharedBoard :: Int -> Board
sharedBoard n =
    [ task7 { taskId = i, dependencies = [max 1 (i - 2) .. i - 1] }
    | i <- [1 .. n]
    ]

findTaskTests :: [TestResult]
findTaskTests =
    [ assertEqual "finds the requested task" (Just task1) (findTask 1 exampleBoard)
    , assertEqual "returns Nothing for an unknown ID" Nothing (findTask (-1) exampleBoard)
    , assertEqual "searches beyond the first task" (Just task6) (findTask 6 exampleBoard)
    ]

dependencyTests :: [TestResult]
dependencyTests =
    [ assertEqual "direct dependencies" [3] (directDependencies 4 exampleBoard)
    , assertEqual "lists shared dependencies once in reverse breadth-first order"
        [2, 1, 3, 5, 4] (transitiveDependencies 6 exampleBoard)
    , assertEqual "an unknown root has no reachable dependencies"
        [] (transitiveDependencies 99 exampleBoard)
    , assertEqual "a cycle does not include the starting task in its own results"
        [1] (transitiveDependencies 10 boardWithCycle)
    , assertEqual "detects a cycle" True (hasCycle boardWithCycle)
    , assertEqual "a shared dependency is not a cycle" False (hasCycle exampleBoard)
    , assertEqual "a self-dependency is a cycle" True (hasCycle [taskDependingOnItself])
    , assertEqual "a missing dependency alone is not a cycle"
        False (hasCycle [taskWithMissingDependency])
    , assertEqual "detects a cycle in a disconnected component"
        True (hasCycle (task7 : boardWithCycle))
    , assertEqual "handles many paths through the same tasks"
        (Right ()) (validateBoard (sharedBoard 100))
    , assertEqual "reaches every earlier task once even when paths overlap"
        [1 .. 99] (sort (transitiveDependencies 100 (sharedBoard 100)))
    , assertEqual "builds a tree with many shared subtrees"
        True (isJust (buildDependencyTree 100 (sharedBoard 100)))
    , assertEqual "builds the expected tree"
        (Just expectedTree) (buildDependencyTree 4 exampleBoard)
    , assertEqual "keeps both branches in the original dependency order"
        (Just (Node task6 [expectedTree, Node task5 [Node task1 []]]))
        (buildDependencyTree 6 exampleBoard)
    , assertEqual "an unrelated cycle does not invalidate a separate tree"
        (Just (Node task7 [])) (buildDependencyTree 7 (task7 : boardWithCycle))
    , assertEqual "rejects an unknown tree root" Nothing (buildDependencyTree 99 exampleBoard)
    , assertEqual "rejects a cyclic tree" Nothing (buildDependencyTree 10 boardWithCycle)
    , assertEqual "rejects a tree with a missing dependency"
        Nothing (buildDependencyTree 7 [taskWithMissingDependency])
    , assertEqual "rejects the whole tree when a later child is missing"
        Nothing (buildDependencyTree 7 [task1, task7 { dependencies = [1, 99] }])
    , assertEqual "counts the levels in a tree" 4 (treeDepth expectedTree)
    , assertEqual "a leaf has depth one" 1 (treeDepth (Node task1 []))
    , assertEqual "depth follows the longest branch even if it comes last"
        (Just 5)
        (fmap treeDepth (buildDependencyTree 6
            [task1, task2, task3, task4, task5, task6 { dependencies = [5, 4] }]))
    ]

addTaskTests :: [TestResult]
addTaskTests =
    [ assertEqual "adds a valid new task"
        (Right (exampleBoard ++ [task7])) (addTask task7 exampleBoard)
    , assertEqual "adds an open task with an unfinished dependency"
        (Right (exampleBoard ++ [pending])) (addTask pending exampleBoard)
    , assertEqual "adds a completed task when all dependencies are Done"
        (Right (exampleBoard ++ [completed])) (addTask completed exampleBoard)
    , assertError "rejects a completed task with an unfinished dependency"
        "Task 7 has incomplete or missing dependencies"
        (addTask (pending { status = Done }) exampleBoard)
    , assertEqual "adds a task to an empty board (edge case)"
        (Right [task7]) (addTask task7 [])
    , assertError "rejects a duplicate ID"
        "Board contains duplicate task IDs"
        (addTask task1 exampleBoard)
    , assertError "rejects a dependency that does not exist"
        "Board contains a non-existing dependency"
        (addTask taskWithMissingDependency exampleBoard)
    , assertError "rejects a task that depends on itself"
        "A task cannot depend on itself"
        (addTask taskDependingOnItself exampleBoard)
    , assertError "rejects a task that would create a cycle"
        "Board contains a dependency cycle"
        (addTask taskClosingCycle boardWaitingForTask21)
    ]
    where
        pending = task7 { dependencies = [1, 4] }
        completed = task7 { status = Done, dependencies = [1, 2] }

removeTaskTests :: [TestResult]
removeTaskTests =
    [ assertEqual "removes a task that nobody depends on"
        (Right [task1, task2, task3, task4, task5])
        (removeTask 6 exampleBoard)
    , assertEqual "removes tasks in the right order"
        (Right [task1, task2, task3, task4])
        (removeTask 6 exampleBoard >>= removeTask 5)
    , assertError "rejects removing a task used as a dependency"
        "Task 1 is still required by other tasks"
        (removeTask 1 exampleBoard)
    , assertError "rejects removing a task used by only one other task"
        "Task 5 is still required by other tasks"
        (removeTask 5 exampleBoard)
    , assertError "rejects an unknown ID"
        "No task exists with ID 99"
        (removeTask 99 exampleBoard)
    , assertError "rejects an absent negative ID"
        "No task exists with ID -1"
        (removeTask (-1) exampleBoard)
    , assertError "rejects removal on an empty board (edge case)"
        "No task exists with ID 1"
        (removeTask 1 [])
    ]

updateStatusTests :: [TestResult]
updateStatusTests =
    [ assertEqual "completes only the requested task when its dependencies are Done"
        (Right boardWithTask3Done) (updateTaskStatus 3 Done exampleBoard)
    , assertEqual "task without dependencies can become Done (edge case)"
        (Right [task7 { status = Done }]) (updateTaskStatus 7 Done [task7])
    , assertEqual "a task is unblocked after its dependency is Done"
        (Right [1, 2, 3, 4])
        (fmap (map taskId . tasksByStatus Done)
            (updateTaskStatus 3 Done exampleBoard >>= updateTaskStatus 4 Done))
    , assertError "rejects Done while a dependency is not Done"
        "Task 4 has incomplete or missing dependencies"
        (updateTaskStatus 4 Done exampleBoard)
    , assertError "rejects Done when a dependency is missing"
        "Task 7 has incomplete or missing dependencies"
        (updateTaskStatus 7 Done [taskWithMissingDependency])
    , assertError "rejects Done while only some dependencies are Done"
        "Task 6 has incomplete or missing dependencies"
        (updateTaskStatus 5 Done exampleBoard >>= updateTaskStatus 6 Done)
    , assertError "cannot reopen a dependency of a completed task as Todo"
        "Reopen task 2 before task 1" (updateTaskStatus 1 Todo exampleBoard)
    , assertError "cannot reopen a dependency of a completed task as Doing"
        "Reopen task 2 before task 1" (updateTaskStatus 1 Doing exampleBoard)
    , assertEqual "keeping a required task Done is allowed"
        (Right exampleBoard) (updateTaskStatus 1 Done exampleBoard)
    , assertEqual "can reopen a task when only unfinished tasks depend on it"
        (Right [task1, task2 { status = Doing }, task3, task4, task5, task6])
        (updateTaskStatus 2 Doing exampleBoard)
    , assertEqual "reopening task 2 blocks task 3 again"
        (Right [3, 4, 6])
        (fmap (map taskId . blockedTasks) (updateTaskStatus 2 Doing exampleBoard))
    , assertEqual "can reopen a chain in reverse dependency order"
        (Right [task1 { status = Todo }, task2 { status = Doing }])
        (updateTaskStatus 2 Doing [task1, task2] >>= updateTaskStatus 1 Todo)
    , assertError "rejects an unknown task ID"
        "No task exists with ID 99"
        (updateTaskStatus 99 Done exampleBoard)
    , assertError "rejects an update on an empty board (edge case)"
        "No task exists with ID 1"
        (updateTaskStatus 1 Done [])
    ]

validateBoardTests :: [TestResult]
validateBoardTests =
    [ assertEqual "accepts a valid board" (Right ()) (validateBoard exampleBoard)
    , assertEqual "accepts an empty board (edge case)" (Right ()) (validateBoard [])
    , assertError "rejects a board with a cycle"
        "Board contains a dependency cycle" (validateBoard boardWithCycle)
    , assertError "rejects duplicate IDs"
        "Board contains duplicate task IDs" (validateBoard [task1, task1])
    , assertError "rejects a dependency that does not exist"
        "Board contains a non-existing dependency"
        (validateBoard [taskWithMissingDependency])
    , assertError "rejects a task that depends on itself"
        "A task cannot depend on itself"
        (validateBoard [taskDependingOnItself])
    , assertError "rejects a completed task with an unfinished dependency"
        "Task 2 has incomplete or missing dependencies"
        (validateBoard [task1 { status = Doing }, task2])
    ]

blockedTasksTests :: [TestResult]
blockedTasksTests =
    [ assertEqual "blocked tasks of the example board"
        [4, 6] (map taskId (blockedTasks exampleBoard))
    , assertEqual "task 4 is no longer blocked after task 3 is Done"
        [6] (map taskId (blockedTasks boardWithTask3Done))
    , assertEqual "a board with no dependencies has no blocked tasks (edge case)"
        [] (map taskId (blockedTasks [task1, task7]))
    , assertEqual "a missing dependency blocks an open task"
        [7] (map taskId (blockedTasks [taskWithMissingDependency]))
    , assertEqual "completed tasks are excluded even on an invalid board"
        [] (blockedTasks [task1 { status = Doing }, task2])
    , assertEqual "empty board has no blocked tasks (edge case)"
        [] (map taskId (blockedTasks []))
    ]

readyTasksTests :: [TestResult]
readyTasksTests =
    [ assertEqual "ready tasks of the example board"
        [3, 5] (map taskId (readyTasks exampleBoard))
    , assertEqual "a task without dependencies is ready"
        [3, 5, 7] (map taskId (readyTasks (exampleBoard ++ [task7])))
    , assertEqual "task 4 becomes ready after task 3 is Done"
        [4, 5] (map taskId (readyTasks boardWithTask3Done))
    , assertEqual "Done tasks are never ready (edge case)"
        [] (map taskId (readyTasks [task1, task2]))
    , assertEqual "a missing dependency prevents readiness"
        [] (readyTasks [taskWithMissingDependency])
    , assertEqual "empty board has no ready tasks (edge case)"
        [] (map taskId (readyTasks []))
    ]

overdueTasksTests :: [TestResult]
overdueTasksTests =
    [ assertEqual "overdue tasks on 2026-11-16"
        [1, 2, 3] (map taskId (overdueTasks "2026-11-16" exampleBoard))
    , assertEqual "no task is overdue before every deadline (edge case)"
        [] (map taskId (overdueTasks "2026-01-01" exampleBoard))
    , assertEqual "a task due on the given date is not overdue (edge case)"
        [1] (map taskId (overdueTasks "2026-11-12" exampleBoard))
    , assertEqual "tasks without a deadline are ignored (edge case)"
        [1, 2, 3, 4, 6] (map taskId (overdueTasks "2099-01-01" exampleBoard))
    , assertEqual "compares deadlines across years"
        [1] (map taskId (overdueTasks "2027-01-01"
            [task1 { deadline = Just "2026-12-31" }, task2 { deadline = Just "2027-01-02" }]))
    , assertEqual "empty board has no overdue tasks (edge case)"
        [] (map taskId (overdueTasks "2026-11-16" []))
    ]

statisticsTests :: [TestResult]
statisticsTests =
    [ assertEqual "counts Todo tasks" 2 (countByStatus Todo exampleBoard)
    , assertEqual "counts Doing tasks" 2 (countByStatus Doing exampleBoard)
    , assertEqual "counts High priority tasks" 3 (countByPriority High exampleBoard)
    , assertEqual "counts Medium priority tasks" 2 (countByPriority Medium exampleBoard)
    , assertEqual "counts Low priority tasks" 1 (countByPriority Low exampleBoard)
    , assertEqual "counts zero priorities on an empty board (edge case)"
        0 (countByPriority High [])
    , assertApprox "completion rate of the example board (2 of 6)"
        33.33 (completionRate exampleBoard)
    , assertApprox "both Todo and Doing count towards the total"
        25 (completionRate [task1, task5, task7, task2 { status = Todo }])
    , assertApprox "completion rate when every task is Done (edge case)"
        100 (completionRate [task1, task2])
    , assertApprox "completion rate when no task is Done (edge case)"
        0 (completionRate [task7])
    , assertApprox "completion rate of an empty board is 0 (edge case)"
        0 (completionRate [])
    ]

pipelineTests :: [TestResult]
pipelineTests =
    [ assertEqual "ready tasks with High priority"
        [3] (readyHighPriority exampleBoard)
    , assertEqual "no ready High priority tasks on an empty board (edge case)"
        [] (readyHighPriority [])
    , assertEqual "overdue High priority tasks that are not Done"
        1 (countOverdueByPriority "2026-11-16" High exampleBoard)
    , assertEqual "no overdue Medium priority tasks"
        0 (countOverdueByPriority "2026-11-16" Medium exampleBoard)
    , assertEqual "counts all overdue open tasks of the requested priority"
        2 (countOverdueByPriority "2026-11-21" Medium exampleBoard)
    , assertEqual "titles of blocked tasks"
        ["Test the features", "Review the project"] (blockedTasksByPriority exampleBoard)
    , assertEqual "sorts mixed priorities from Low to High and preserves ties"
        [title task7, title task4, title task6, title task5]
        (blockedTasksByPriority mixedPriorities)
    , assertEqual "excludes blocked tasks even when they have high priority"
        [3] (readyHighPriority mixedPriorities)
    , assertEqual "no blocked tasks on an empty board (edge case)"
        [] (blockedTasksByPriority [])
    ]
    where
        mixedPriorities =
            [ task1, task2, task3
            , task5 { priority = High, dependencies = [3] }
            , task4, task6
            , task7 { priority = Low, dependencies = [3] }
            ]

suites :: [(String, [TestResult])]
suites =
    [ ("findTask", findTaskTests)
    , ("Dependencies and trees", dependencyTests)
    , ("addTask", addTaskTests)
    , ("removeTask", removeTaskTests)
    , ("updateTaskStatus", updateStatusTests)
    , ("validateBoard", validateBoardTests)
    , ("blockedTasks", blockedTasksTests)
    , ("readyTasks", readyTasksTests)
    , ("overdueTasks", overdueTasksTests)
    , ("Statistics", statisticsTests)
    , ("Pipelines", pipelineTests)
    ]

printResult :: TestResult -> IO ()
printResult result
    | passed result = putStrLn ("  [PASS] " ++ testName result)
    | otherwise = do
        putStrLn ("  [FAIL] " ++ testName result)
        putStrLn ("         " ++ details result)

printSuite :: (String, [TestResult]) -> IO ()
printSuite (name, results) = do
    putStrLn name
    mapM_ printResult results

main :: IO ()
main = do
    mapM_ printSuite suites
    let results = concatMap snd suites
        failures = length (filter (not . passed) results)
    putStrLn ""
    putStrLn (show (length results - failures) ++ " passed, "
              ++ show failures ++ " failed")
    when (failures > 0) exitFailure
