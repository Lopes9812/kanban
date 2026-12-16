module Domain
    ( findTask, nextTaskId, addTask, removeTask, updateTask, updateTaskStatus
    , validTitle, validDate, validateBoard, checkedBoard, validateCompletion
    , directDependencies, transitiveDependencies, hasCycle, topologicalOrder
    , buildDependencyTree, foldTree, treeDepth, executionOrder
    , dependenciesDone, openTasks, blockedTasks, readyTasks, overdueTasks, overdueOpenTasks
    , tasksByStatus, tasksByPriority, tasksByDeadline, searchTitle
    , countByStatus, countByPriority, completionRate
    , readyHighPriority, countOverdueByPriority, blockedTasksByPriority
    ) where

import Data.Char (isControl, isSpace, toLower)
import Data.List (find, isInfixOf, sortBy, sortOn)
import Data.Time (Day)
import Text.Read (readMaybe)
import Dependencies
import Model

-- Generate candidates as Integer and convert only the first free ID.
nextTaskId :: Board -> Maybe TaskId
nextTaskId board =
    case find (\n -> n `notElem` used) [1..] of
        Just n | n <= toInteger (maxBound :: TaskId) -> Just (fromInteger n)
        _ -> Nothing
    where
        used = map (\task -> toInteger (taskId task)) board

validTitle :: String -> Bool
validTitle name = not (all isSpace name || any isControl name)

-- Dates are compared as strings, so require a real date in this exact format.
validDate :: String -> Bool
validDate date
    | length date /= 10 = False
    | otherwise =
        case readMaybe date :: Maybe Day of
            Nothing -> False
            Just day -> show day == date

dependenciesDone :: Board -> Task -> Bool
dependenciesDone board = check
    where
        completed = map taskId (tasksByStatus Done board)

        check :: Task -> Bool
        check task = all (\tid -> tid `elem` completed) (dependencies task)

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
    | any (\task -> not (validTitle (title task))) board = Left "Invalid task title"
    | any invalidDeadline board = Left "Invalid deadline"
    | otherwise = do
        _ <- topologicalOrder board
        validateCompletion board
    where
        invalidDeadline :: Task -> Bool
        invalidDeadline task =
            case deadline task of
                Nothing -> False
                Just date -> not (validDate date)

checkedBoard :: Board -> Either String Board
checkedBoard board = do
    validateBoard board
    return board

addTask :: Task -> Board -> Either String Board
addTask task board = checkedBoard (board ++ [task])

removeTask :: TaskId -> Board -> Either String Board
removeTask target board
    | findTask target board == Nothing = Left ("No task exists with ID " ++ show target)
    | any (\task -> target `elem` dependencies task) remaining =
        Left ("Task " ++ show target ++ " is still required by other tasks")
    | otherwise = checkedBoard remaining
    where
        remaining = filter (\task -> taskId task /= target) board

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
        Just task ->
            case dependent of
                Nothing -> updateTask target (task { status = newStatus }) board
                Just other -> Left ("Move task " ++ show (taskId other)
                                   ++ " to Todo before reopening task " ++ show target)
    where
        dependent :: Maybe Task
        dependent
            | newStatus == Done = Nothing
            | otherwise = find needsTarget board

        needsTarget :: Task -> Bool
        needsTarget task = status task /= Todo && target `elem` dependencies task

-- Completed tasks are already satisfied. Within each group, prefer High priority.
executionOrder :: Board -> Either String [Task]
executionOrder board = do
    validateBoard board
    let pending = sortBy higherFirst (openTasks board)
    return (orderTasks pending)
    where
        higherFirst :: Task -> Task -> Ordering
        higherFirst a b = compare (priority b) (priority a)

tasksByDeadline :: Maybe String -> Board -> [Task]
tasksByDeadline selected board = filter (\task -> deadline task == selected) board

searchTitle :: String -> Board -> [Task]
searchTitle text board = filter matches board
    where
        query = map toLower text

        matches :: Task -> Bool
        matches task = query `isInfixOf` map toLower (title task)

tasksByStatus :: Status -> Board -> [Task]
tasksByStatus selected board = filter (\task -> status task == selected) board

tasksByPriority :: Priority -> Board -> [Task]
tasksByPriority selected board = filter (\task -> priority task == selected) board

countByStatus :: Status -> Board -> Int
countByStatus selected board = length (tasksByStatus selected board)

countByPriority :: Priority -> Board -> Int
countByPriority selected board = length (tasksByPriority selected board)

openTasks :: Board -> [Task]
openTasks board = filter (\task -> status task /= Done) board

blockedTasks :: Board -> [Task]
blockedTasks board = filter (not . dependenciesDone board) (openTasks board)

readyTasks :: Board -> [Task]
readyTasks board = filter (dependenciesDone board) (openTasks board)

-- The report also checks past deadlines on completed tasks.
overdueTasks :: String -> Board -> [Task]
overdueTasks today board = filter pastDeadline board
    where
        pastDeadline :: Task -> Bool
        pastDeadline task =
            case deadline task of
                Nothing -> False
                Just date -> date < today

overdueOpenTasks :: String -> Board -> [Task]
overdueOpenTasks today board = overdueTasks today (openTasks board)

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
countOverdueByPriority today selected board =
    countByPriority selected (overdueOpenTasks today board)

-- Ties keep the original board order.
blockedTasksByPriority :: Board -> [String]
blockedTasksByPriority board = map title ordered
    where
        ordered = sortOn priority (blockedTasks board)
