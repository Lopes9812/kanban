module Domain
    ( findTask, nextTaskId, addTask, removeTask, updateTask, updateTaskStatus
    , validTitle, validDate, validateBoard, checkedBoard, validateCompletion
    , directDependencies, transitiveDependencies, hasCycle, topologicalOrder
    , buildDependencyTree, foldTree, treeDepth, executionOrder
    , dependenciesDone, openTasks, blockedTasks, readyTasks, overdueTasks
    , tasksByStatus, tasksByPriority, tasksByDeadline, searchTitle
    , countByStatus, countByPriority, completionRate
    , readyHighPriority, countOverdueByPriority, blockedTasksByPriority
    ) where

import Data.Char (isControl, isSpace, toLower)
import Data.List (find, isInfixOf, sortBy, sortOn)
import Data.Time (Day, defaultTimeLocale, parseTimeM)
import Dependencies
import Model

-- Only try IDs up to the first free one, including gaps left by removals.
nextTaskId :: Board -> Maybe TaskId
nextTaskId board = find (`notElem` used) [1..]
    where
        used = map taskId board

validTitle :: String -> Bool
validTitle name = not (all isSpace name || any isControl name)

-- Dates are compared as strings, so require a real date in this exact format.
validDate :: String -> Bool
validDate date =
    case parseTimeM False defaultTimeLocale "%Y-%m-%d" date :: Maybe Day of
        Just day -> length date == 10 && show day == date
        Nothing -> False

dependenciesDone :: Board -> Task -> Bool
dependenciesDone board = all (`elem` completed) . dependencies
    where
        completed = map taskId (tasksByStatus Done board)

-- A Todo task may be blocked. Doing and Done require finished dependencies.
validateCompletion :: Board -> Either String ()
validateCompletion board =
    case find blocked board of
        Nothing -> Right ()
        Just task -> Left ("Task " ++ show (taskId task) ++ " has incomplete or missing dependencies")
    where
        blocked :: Task -> Bool
        blocked task = status task /= Todo && not (dependenciesDone board task)

validateBoard :: Board -> Either String ()
validateBoard board
    | any (not . validTitle . title) board = Left "Invalid task title"
    | any (not . maybe True validDate . deadline) board = Left "Invalid deadline"
    | otherwise = do
        validateDependencies board
        validateCompletion board

checkedBoard :: Board -> Either String Board
checkedBoard board = do
    validateBoard board
    return board

addTask :: Task -> Board -> Either String Board
addTask task board = checkedBoard (board ++ [task])

removeTask :: TaskId -> Board -> Either String Board
removeTask target board
    | findTask target board == Nothing = Left ("No task exists with ID " ++ show target)
    | any (elem target . dependencies) remaining =
        Left ("Task " ++ show target ++ " is still required by other tasks")
    | otherwise = Right remaining
    where
        remaining = filter ((/= target) . taskId) board

-- An edit keeps the ID and the position of the task on the board.
updateTask :: TaskId -> Task -> Board -> Either String Board
updateTask target edited board
    | target /= taskId edited = Left "A task's ID cannot change"
    | findTask target board == Nothing = Left ("No task exists with ID " ++ show target)
    | otherwise = checkedBoard (map replace board)
    where
        replace :: Task -> Task
        replace task
            | taskId task == target = edited
            | otherwise = task

updateTaskStatus :: TaskId -> Status -> Board -> Either String Board
updateTaskStatus target newStatus board =
    case findTask target board of
        Nothing -> Left ("No task exists with ID " ++ show target)
        Just task
            | newStatus /= Done, Just other <- find needsTarget board ->
                Left ("Move task " ++ show (taskId other) ++ " to Todo before reopening task " ++ show target)
            | otherwise -> updateTask target (task { status = newStatus }) board
    where
        needsTarget :: Task -> Bool
        needsTarget task = status task /= Todo && target `elem` dependencies task

-- Completed tasks are already satisfied. Within each group, prefer High priority.
executionOrder :: Board -> Either String [Task]
executionOrder board = do
    validateBoard board
    return (orderTasks (sortBy higherFirst (openTasks board)))
    where
        higherFirst :: Task -> Task -> Ordering
        higherFirst a b = compare (priority b) (priority a)

tasksByDeadline :: Maybe String -> Board -> [Task]
tasksByDeadline selected = filter ((== selected) . deadline)

searchTitle :: String -> Board -> [Task]
searchTitle text = filter (isInfixOf (map toLower text) . map toLower . title)

tasksByStatus :: Status -> Board -> [Task]
tasksByStatus selected = filter ((== selected) . status)

tasksByPriority :: Priority -> Board -> [Task]
tasksByPriority selected = filter ((== selected) . priority)

countByStatus :: Status -> Board -> Int
countByStatus selected = length . tasksByStatus selected

countByPriority :: Priority -> Board -> Int
countByPriority selected = length . tasksByPriority selected

openTasks :: Board -> [Task]
openTasks = filter ((/= Done) . status)

blockedTasks :: Board -> [Task]
blockedTasks board = filter (not . dependenciesDone board) (openTasks board)

readyTasks :: Board -> [Task]
readyTasks board = filter (dependenciesDone board) (openTasks board)

-- Dates use YYYY-MM-DD. A task without a deadline is never overdue.
overdueTasks :: String -> Board -> [Task]
overdueTasks today = filter (maybe False (< today) . deadline)

-- Count completed tasks and all tasks in a single pass.
completionRate :: Board -> Float
completionRate board =
    case foldr count (0, 0) board of
        (_, 0) -> 0
        (done, total) -> fromIntegral done / fromIntegral total * 100
    where
        count :: Task -> (Int, Int) -> (Int, Int)
        count task (done, total)
            | status task == Done = (done + 1, total + 1)
            | otherwise = (done, total + 1)

readyHighPriority :: Board -> [TaskId]
readyHighPriority = map taskId . tasksByPriority High . readyTasks

countOverdueByPriority :: String -> Priority -> Board -> Int
countOverdueByPriority today selected =
    countByPriority selected . overdueTasks today . openTasks

-- Ties keep the original board order.
blockedTasksByPriority :: Board -> [String]
blockedTasksByPriority = map title . sortOn priority . blockedTasks
