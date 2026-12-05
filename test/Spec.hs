module Main where

import Domain
import Model
import Sample
import Data.List (sort)
import Data.Either (isRight)
import System.Exit (exitFailure)

testFindTask :: String
testFindTask =
    let result1 =
            case findTask 1 exampleBoard of
                Just task
                    | taskId task == 1 -> "Passed"
                    | otherwise -> "Failed: a task with the wrong ID was found."
                Nothing -> "Failed: task with ID 1 was not found."
        result2 =
            case findTask (-1) exampleBoard of
                Just _ -> "Failed: a task was found when none should exist."
                Nothing -> "Passed"
    in "Find existing task: " ++ result1
       ++ "\nFind non-existing task: " ++ result2

testAddTask :: String
testAddTask =
    let result1 =
            case addTask task7 exampleBoard of
                Left _  -> "Failed"
                Right _ -> "Passed"
        result2 =
            case addTask task1 exampleBoard of
                Left _  -> "Passed"
                Right _ -> "Failed: a task with a duplicate ID was added."
    in "Add new task: " ++ result1
       ++ "\nAdd duplicate task: " ++ result2

testRemoveTask :: String
testRemoveTask =
    let result1 =
            case removeTask 6 exampleBoard of
                Left _  -> "Failed"
                Right _ -> "Passed"
        result2 =
            case removeTask (-1) exampleBoard of
                Left _  -> "Passed"
                Right _ -> "Failed"
    in "Remove existing task: " ++ result1
       ++ "\nRemove non-existing task: " ++ result2

testStatuses :: String
testStatuses =
    let result1 =
            if countByStatus Todo exampleBoard == 2
                then "Passed"
                else "Failed: incorrect Todo count"
        result2 =
            if countByStatus Doing exampleBoard == 2
                then "Passed"
                else "Failed: incorrect Doing count"
    in "Count Todo tasks: " ++ result1
       ++ "\nCount Doing tasks: " ++ result2

testDependencies :: String
testDependencies =
    let result1 =
            if sort (directDependencies 4 exampleBoard) == [3]
                then "Passed"
                else "Failed"
        result2 =
            if sort (transitiveDependencies 6 exampleBoard) == [1, 2, 3, 4, 5]
                then "Passed"
                else "Failed"
    in "Direct dependencies: " ++ result1
       ++ "\nTransitive dependencies: " ++ result2

testCycles :: String
testCycles =
    let result1 =
            if hasCycle boardWithCycle
                then "Passed"
                else "Failed: cycle was not detected"
        result2 =
            if not (hasCycle exampleBoard)
                then "Passed"
                else "Failed: a non-existent cycle was detected"
    in "Detect existing cycle: " ++ result1
       ++ "\nDetect absent cycle: " ++ result2

testBuildTree :: String
testBuildTree =
    let result1 =
            case buildDependencyTree 4 exampleBoard of
                Just tree ->
                    if tree == expectedTree
                        then "Passed"
                        else "Failed: tree differs from expected result"
                Nothing -> "Failed: could not build the tree"
        result2 =
            case buildDependencyTree 10 boardWithCycle of
                Just _ -> "Failed: built a tree with circular dependencies"
                Nothing -> "Passed"
    in "Build dependency tree: " ++ result1
       ++ "\nReject cyclic dependency tree: " ++ result2

testTreeDepth :: String
testTreeDepth =
    let result =
            if treeDepth expectedTree == 4
                then "Passed"
                else "Failed"
    in "Tree depth: " ++ result

 
data TestResult = TestResult
    { testName :: String
    , passed   :: Bool
    , details  :: String
    }
 
assertEqual :: (Eq a, Show a) => String -> a -> a -> TestResult
assertEqual name expected actual =
    TestResult name (expected == actual)
        ("expected " ++ show expected ++ " but got " ++ show actual)
 
assertApprox :: String -> Double -> Double -> TestResult
assertApprox name expected actual =
    TestResult name (abs (expected - actual) < 0.01)
        ("expected about " ++ show expected ++ " but got " ++ show actual)
 
assertError :: Show b => String -> String -> Either String b -> TestResult
assertError name expected result =
    TestResult name (either (== expected) (const False) result)
        ("expected the error " ++ show expected ++ " but got "
         ++ either show (("success: " ++) . show) result)
 
assertRight :: Show a => String -> Either a b -> TestResult
assertRight name result =
    TestResult name (isRight result)
        ("expected success (Right) but got the error: " ++ either show (const "") result)
 
sortedIds :: Board -> [TaskId]
sortedIds = sort . map taskId
 
statusIn :: TaskId -> Either String Board -> Either String (Maybe Status)
statusIn target = fmap (fmap status . findTask target)

 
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
 

addTaskTests :: [TestResult]
addTaskTests =
    [ assertEqual "adds a valid new task"
        (Right [1, 2, 3, 4, 5, 6, 7])
        (fmap sortedIds (addTask task7 exampleBoard))
    , assertEqual "adds a task whose dependencies exist"
        (Right [1, 2, 3, 4, 5, 6, 7])
        (fmap sortedIds (addTask (task7 { dependencies = [1, 2] }) exampleBoard))
    , assertEqual "adds a task to an empty board (edge case)"
        (Right [7])
        (fmap sortedIds (addTask task7 []))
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
 
removeTaskTests :: [TestResult]
removeTaskTests =
    [ assertEqual "removes a task that nobody depends on"
        (Right [1, 2, 3, 4, 5])
        (fmap sortedIds (removeTask 6 exampleBoard))
    , assertEqual "removes tasks in the right order"
        (Right [1, 2, 3, 4])
        (fmap sortedIds (removeTask 6 exampleBoard >>= removeTask 5))
    , assertError "rejects removing a task used as a dependency"
        "Task 1 is still required by other tasks"
        (removeTask 1 exampleBoard)
    , assertError "rejects removing a task used by only one other task"
        "Task 5 is still required by other tasks"
        (removeTask 5 exampleBoard)
    , assertError "rejects an unknown ID"
        "No task exists with ID 99"
        (removeTask 99 exampleBoard)
    , assertError "rejects removal on an empty board (edge case)"
        "No task exists with ID 1"
        (removeTask 1 [])
    ]
 
updateStatusTests :: [TestResult]
updateStatusTests =
    [ assertEqual "task with all dependencies Done can become Done"
        (Right (Just Done))
        (statusIn 3 (updateTaskStatus 3 Done exampleBoard))
    , assertEqual "updating one task keeps the other tasks"
        (Right [1, 2, 3, 4, 5, 6])
        (fmap sortedIds (updateTaskStatus 3 Done exampleBoard))
    , assertEqual "task without dependencies can become Done (edge case)"
        (Right (Just Done))
        (statusIn 7 (updateTaskStatus 7 Done (exampleBoard ++ [task7])))
    , assertEqual "a task is unblocked after its dependency is Done"
        (Right (Just Done))
        (statusIn 4 (updateTaskStatus 3 Done exampleBoard >>= updateTaskStatus 4 Done))
    , assertError "rejects Done while a dependency is not Done"
        "Task 4 has incomplete or missing dependencies"
        (updateTaskStatus 4 Done exampleBoard)
    , assertError "rejects Done while only some dependencies are Done"
        "Task 6 has incomplete or missing dependencies"
        (updateTaskStatus 6 Done exampleBoard)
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
    ]
 
 
blockedTasksTests :: [TestResult]
blockedTasksTests =
    [ assertEqual "blocked tasks of the example board"
        [4, 6] (map taskId (blockedTasks exampleBoard))
    , assertEqual "task 4 is no longer blocked after task 3 is Done"
        [6] (map taskId (blockedTasks boardWithTask3Done))
    , assertEqual "a board with no dependencies has no blocked tasks (edge case)"
        [] (map taskId (blockedTasks [task1, task7]))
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
    , assertEqual "empty board has no overdue tasks (edge case)"
        [] (map taskId (overdueTasks "2026-11-16" []))
    ]
 
statisticsTests :: [TestResult]
statisticsTests =
    [ assertEqual "counts High priority tasks" 3 (countByPriority High exampleBoard)
    , assertEqual "counts Medium priority tasks" 2 (countByPriority Medium exampleBoard)
    , assertEqual "counts Low priority tasks" 1 (countByPriority Low exampleBoard)
    , assertEqual "counts zero priorities on an empty board (edge case)"
        0 (countByPriority High [])
    , assertApprox "completion rate of the example board (2 of 6)"
        33.33 (realToFrac (completionRate exampleBoard))
    , assertApprox "completion rate when every task is Done (edge case)"
        100 (realToFrac (completionRate [task1, task2]))
    , assertApprox "completion rate when no task is Done (edge case)"
        0 (realToFrac (completionRate [task4, task6]))
    , assertApprox "completion rate of an empty board is 0 (edge case)"
        0 (realToFrac (completionRate []))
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
    , assertEqual "titles of blocked tasks"
        ["Test the features", "Review the project"] (blockedTasksByPriority exampleBoard)
    , assertEqual "no blocked tasks on an empty board (edge case)"
        [] (blockedTasksByPriority [])
    ]

 
newSuites :: [(String, [TestResult])]
newSuites =
    [ ("addTask", addTaskTests)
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
 
runNewTests :: IO ()
runNewTests = do
    putStrLn "Phase 2 tests"
    mapM_ printSuite newSuites
    let allResults = concatMap snd newSuites
        failures = length (filter (not . passed) allResults)
    putStrLn ""
    putStrLn (show (length allResults - failures) ++ " passed, "
              ++ show failures ++ " failed")
    if failures == 0 then return () else exitFailure
    
main :: IO ()
main = do
    putStrLn "Running tests..."
    putStrLn testFindTask
    putStrLn testAddTask
    putStrLn testRemoveTask
    putStrLn testStatuses
    putStrLn testDependencies
    putStrLn testCycles
    putStrLn testBuildTree
    putStrLn testTreeDepth
    putStrLn ""
    runNewTests
