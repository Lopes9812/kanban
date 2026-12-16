module Main where

import Domain
import Model
import Sample
import Parsing
import Persistence
import Data.Either (isLeft)
import System.Directory (removeFile)
import System.IO (hClose, openTempFile)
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
        (do tree <- buildDependencyTree 6 reversedBranches
            return (treeDepth tree))
    ]
    where
        reversedBranches = [task1, task2, task3, task4, task5, task6 { dependencies = [5, 4] }]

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
        (do withoutSix <- removeTask 6 exampleBoard
            removeTask 5 withoutSix)
    , assertEqual "removing the last task leaves an empty board"
        (Right []) (removeTask 7 [task7])
    , assertError "removal cannot return a board with an unrelated cycle"
        "Board contains a dependency cycle" (removeTask 7 (task7 : boardWithCycle))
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
        (do afterThree <- updateTaskStatus 3 Done exampleBoard
            afterFour <- updateTaskStatus 4 Done afterThree
            return (map taskId (tasksByStatus Done afterFour)))
    , assertError "rejects Done while a dependency is not Done"
        "Task 4 has incomplete or missing dependencies"
        (updateTaskStatus 4 Done exampleBoard)
    , assertError "rejects Done when a dependency is missing"
        "Board contains a non-existing dependency"
        (updateTaskStatus 7 Done [taskWithMissingDependency])
    , assertError "rejects Done while only some dependencies are Done"
        "Task 6 has incomplete or missing dependencies"
        (do afterFive <- updateTaskStatus 5 Done exampleBoard
            updateTaskStatus 6 Done afterFive)
    , assertError "cannot reopen a dependency of a completed task as Todo"
        "Move task 2 to Todo before reopening task 1" (updateTaskStatus 1 Todo exampleBoard)
    , assertError "cannot reopen a dependency of a completed task as Doing"
        "Move task 2 to Todo before reopening task 1" (updateTaskStatus 1 Doing exampleBoard)
    , assertEqual "keeping a required task Done is allowed"
        (Right exampleBoard) (updateTaskStatus 1 Done exampleBoard)
    , assertError "cannot start a task with unfinished dependencies"
        "Task 4 has incomplete or missing dependencies"
        (updateTaskStatus 4 Doing exampleBoard)
    , assertEqual "can start a task once its dependencies are complete"
        (Right [task1, task2, task3 { status = Done }, task4 { status = Doing }, task5, task6])
        (updateTaskStatus 4 Doing boardWithTask3Done)
    , assertError "cannot reopen a task needed by a task in progress"
        "Move task 3 to Todo before reopening task 2"
        (updateTaskStatus 2 Doing exampleBoard)
    , assertEqual "moving task 3 back to Todo allows task 2 to reopen"
        (Right [3, 4, 6])
        (do afterThree <- updateTaskStatus 3 Todo exampleBoard
            afterTwo <- updateTaskStatus 2 Doing afterThree
            return (map taskId (blockedTasks afterTwo)))
    , assertEqual "can reopen a chain in reverse dependency order"
        (Right [task1 { status = Todo }, task2 { status = Todo }])
        (do afterTwo <- updateTaskStatus 2 Todo [task1, task2]
            updateTaskStatus 1 Todo afterTwo)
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
    , assertEqual "the open overdue list excludes completed tasks"
        [3] (map taskId (overdueOpenTasks "2026-11-16" exampleBoard))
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
            , task5 { status = Todo, priority = High, dependencies = [3] }
            , task4, task6
            , task7 { priority = Low, dependencies = [3] }
            ]

editTests :: [TestResult]
editTests =
    [ assertEqual "IDs start at one" (Just 1) (nextTaskId [])
    , assertEqual "reuse a gap in an unsorted board" (Just 2) (nextTaskId [task3, task1])
    , assertEqual "a large ID does not prevent filling the first gap"
        (Just 2) (nextTaskId [task1, task7 { taskId = maxBound }])
    , assertEqual "edit keeps the position and changes only the chosen task"
        (Right [task1, edited, task3]) (updateTask 2 edited [task1, task2, task3])
    , assertError "cannot change an ID" "A task's ID cannot change"
        (updateTask 1 task2 exampleBoard)
    , assertError "cannot edit an absent task" "No task exists with ID 7"
        (updateTask 7 task7 exampleBoard)
    , assertEqual "add a dependency" (Right (exampleBoard ++ [linked]))
        (updateTask 7 linked (exampleBoard ++ [task7]))
    , assertEqual "remove dependencies" (Right (exampleBoard ++ [task7]))
        (updateTask 7 task7 (exampleBoard ++ [linked]))
    , assertError "an edit cannot introduce an indirect cycle"
        "Board contains a dependency cycle"
        (updateTask 3 (task3 { dependencies = [6] }) exampleBoard)
    , assertError "cannot block a task in progress by editing it"
        "Task 5 has incomplete or missing dependencies"
        (updateTask 5 (task5 { dependencies = [4] }) exampleBoard)
    , assertError "reject repeated edges" "Repeated dependency"
        (addTask (task7 { dependencies = [1,1] }) exampleBoard)
    , assertError "reject negative IDs" "Task IDs must be positive"
        (addTask (task7 { taskId = -1 }) [])
    , assertError "reject blank titles" "Invalid task title" (addTask (task7 { title = " " }) [])
    , assertError "reject dates outside the calendar" "Invalid deadline"
        (addTask (task7 { deadline = Just "2026-02-29" }) [])
    , assertEqual "search is case insensitive" [task4, task3]
        (searchTitle "FEAT" [task4, task1, task3])
    , assertEqual "filter by deadline" [task3] (tasksByDeadline (deadline task3) exampleBoard)
    , assertEqual "find tasks without a date" [task5] (tasksByDeadline Nothing exampleBoard)
    ]
    where
        edited = task2 { title = "New data", deadline = Nothing, priority = Low }
        linked = task7 { dependencies = [4,5] }

orderTests :: [TestResult]
orderTests =
    [ assertEqual "topological order works even if children are listed last"
        (Right [task1, task2, task3, task4]) (topologicalOrder [task4, task3, task2, task1])
    , assertEqual "empty plan" (Right []) (executionOrder [])
    , assertEqual "finished tasks are not planned again" (Right []) (executionOrder [task2,task1])
    , assertEqual "show original tasks, including links to finished tasks"
        (Right [task3, task5, task4, task6]) (executionOrder exampleBoard)
    , assertEqual "priority breaks ties within a group of ready tasks"
        (Right [task3, task7, task5, task4, task6]) (executionOrder (exampleBoard ++ [task7]))
    , assertEqual "equal priorities keep board order rather than ID order"
        (Right [task7, task4 { dependencies = [] }])
        (executionOrder [task7, task4 { dependencies = [] }])
    , assertEqual "a high priority cannot skip a prerequisite"
        (Right [task5, urgent]) (executionOrder [urgent, task5, task1])
    , assertError "never return a partial plan after a cycle"
        "Board contains a dependency cycle" (executionOrder (task7 : boardWithCycle))
    , assertError "a missing dependency cannot be scheduled"
        "Board contains a non-existing dependency" (topologicalOrder [taskWithMissingDependency])
    , assertEqual "fold counts the nodes in the example chain"
        (4 :: Int) (foldTree (\_ sizes -> 1 + sum sizes) expectedTree)
    ]
    where
        urgent = task7 { priority = High, dependencies = [5] }

parsingTests :: [TestResult]
parsingTests =
    [ assertEqual "empty file" (Right []) (parseBoard "")
    , assertEqual "save and parse a complete board"
        (Right exampleBoard) (parseBoard (boardToCSV exampleBoard))
    , assertEqual "quote commas, quotes, accents and pipes"
        "7,\"Revisão, \"\"A\"\" | B\",Todo,Medium,,\n" (boardToCSV [quoted])
    , assertEqual "preserve a quoted title" (Right [quoted]) (parseBoard (boardToCSV [quoted]))
    , assertEqual "later rows may define earlier dependencies"
        (Right [task2, task1]) (parseBoard (boardToCSV [task2, task1]))
    , assertEqual "Windows lines and leap day" (Right [leap])
        (parseBoard "7,Create tests,Todo,Medium,2028-02-29,\r\n")
    , assertEqual "legacy demo fields" (Right [task7])
        (parseBoard "7|Create tests|Todo|Medium|-|")
    , assertError "bad date points to the right line" "Line 2: Invalid date (use YYYY-MM-DD)"
        (parseBoard "1,A,Todo,Low,,\n2,B,Todo,High,2026-02-29,1")
    , assertError "reject an incomplete row" "Line 1: Expected six fields"
        (parseBoard "1,Item,Todo,High,")
    , assertError "reject a blank title" "Line 1: Invalid task title" (parseBoard "1, ,Done,Low,,")
    , assertError "reject an unknown status" "Line 1: Expected Todo, Doing or Done"
        (parseBoard "1,X,Waiting,Low,,")
    , assertError "reject an unknown priority" "Line 1: Expected Low, Medium or High"
        (parseBoard "1,X,Todo,Urgent,,")
    , assertError "reject an unfinished quote" "Line 1: Unclosed quote"
        (parseBoard "1,\"Test,Todo,Low,,")
    , assertError "reject characters after the closing quote"
        "Line 1: Expected a comma after the closing quote" (parseBoard "1,\"X\"Y,Todo,Low,,")
    , assertError "reject a non-numeric dependency" "Line 1: Expected a positive ID"
        (parseBoard "1,X,Todo,High,,2 a")
    , assertError "reject empty dependency IDs in the demo format" "Line 1: Empty dependency ID"
        (parseBoard "1|X|Todo|High|-|2,,3")
    , assertEqual "Enter keeps the existing dependencies" (Right [3])
        (parseDependencyInput [3] "")
    , assertEqual "whitespace cannot clear dependencies" (Right [3])
        (parseDependencyInput [3] "  \t ")
    , assertEqual "n clears dependencies" (Right [])
        (parseDependencyInput [3] "n")
    , assertEqual "a new list replaces the old dependencies" (Right [1,2])
        (parseDependencyInput [3] " 1  2 ")
    , assertEqual "the menu command n is not a dependency ID in a file" True
        (isLeft (parseBoard "1,X,Todo,High,,n"))
    , assertError "reject a zero ID" "Expected a positive ID" (parseId "0")
    , assertEqual "accept the largest valid ID"
        (Right maxBound) (parseId (show (maxBound :: TaskId)))
    , assertError "reject non-decimal notation" "Expected a positive ID" (parseId "0x10")
    , assertError "reject overflow" "Expected a positive ID"
        (parseId (show (toInteger (maxBound :: Int) + 1)))
    , assertError "reject a cycle across rows" "Board contains a dependency cycle"
        (parseBoard "1,A,Todo,Low,,2\n2,B,Todo,Medium,,1")
    , assertError "check status rules during loading" "Task 2 has incomplete or missing dependencies"
        (parseBoard "1,A,Todo,Low,,\n2,B,Doing,Medium,,1")
    ]
    where
        quoted = task7 { title = "Revisão, \"A\" | B" }
        leap = task7 { deadline = Just "2028-02-29" }

-- Use a temporary file so running the tests never changes the sample data.
fileTests :: IO [TestResult]
fileTests = do
    demo <- loadBoard "data/demo.txt"
    let demoPlan :: Either String [TaskId]
        demoPlan = do
            tasks <- demo
            plan <- executionOrder tasks
            return (map taskId plan)
    (path, handle) <- openTempFile "." "haskban-test.csv"
    hClose handle
    let board = exampleBoard ++ [task7 { title = "Revisão, versão final" }]
    saved <- saveBoard path board
    loaded <- loadBoard path
    invalid <- saveBoard path boardWithCycle
    preserved <- loadBoard path
    -- A lone surrogate cannot be encoded in UTF-8. The write fails after it starts.
    failedWrite <- saveText path "partial\xD800"
    afterFailure <- loadBoard path
    removeFile path
    missing <- loadBoard path
    return
        [ assertEqual "load the demonstration board" (Right [1..10])
            (do tasks <- demo
                return (map taskId tasks))
        , assertEqual "plan the demo in groups of available tasks"
            (Right [4,5,6,8,7,10,9]) demoPlan
        , assertEqual "write the board" (Right ()) saved
        , assertEqual "read back the exact tasks" (Right board) loaded
        , assertError "reject invalid data before writing" "Board contains a dependency cycle" invalid
        , assertEqual "failed validation preserves the file" (Right board) preserved
        , assertEqual "report a UTF-8 encoding failure" True (isLeft failedWrite)
        , assertEqual "a failed write preserves the previous board" (Right board) afterFailure
        , assertEqual "missing file returns an error" True (isLeft missing)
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
    , ("Editing and searching", editTests)
    , ("Execution order", orderTests)
    , ("Parsing", parsingTests)
    ]

formatResult :: TestResult -> String
formatResult result
    | passed result = "  [PASS] " ++ testName result
    | otherwise = "  [FAIL] " ++ testName result ++ "\n         " ++ details result

formatSuite :: (String, [TestResult]) -> String
formatSuite (name, results) = unlines (name : map formatResult results)

main :: IO ()
main = do
    files <- fileTests
    let allSuites = suites ++ [("File operations", files)]
    putStr (concatMap formatSuite allSuites)
    let results = concatMap snd allSuites
        successes = length (filter passed results)
        failures = length results - successes
    putStrLn ""
    putStrLn (show successes ++ " passed, "
              ++ show failures ++ " failed")
    if failures > 0 then exitFailure else return ()
