module Domain
    ( findTask, addTask, removeTask, updateTaskStatus, validateBoard
    , directDependencies, transitiveDependencies, hasCycle, buildDependencyTree, treeDepth
    , dependenciesDone, validateCompletion, openTasks, blockedTasks, readyTasks, overdueTasks
    , tasksByStatus, tasksByPriority, countByStatus, countByPriority, completionRate
    , readyHighPriority, countOverdueByPriority, blockedTasksByPriority
    ) where

import Model
import Dependencies
import Data.List (find, sortOn)
import Data.Maybe (isNothing)
import qualified Data.IntSet as Set

findTask :: TaskId -> Board -> Maybe Task
findTask target = find ((== target) . taskId)

directDependencies :: TaskId -> Board -> [TaskId]
directDependencies target = maybe [] dependencies . findTask target

-- All tasks in the same query share the set of completed IDs.
dependenciesDone :: Board -> Task -> Bool
dependenciesDone board = all (`Set.member` completed) . dependencies
    where
        completed = Set.fromList (map taskId (tasksByStatus Done board))

-- Checking every completed task also covers indirect dependencies.
validateCompletion :: Board -> Either String ()
validateCompletion board =
    case find (not . dependenciesDone board) (tasksByStatus Done board) of
        Nothing -> Right ()
        Just task -> Left ("Task " ++ show (taskId task) ++ " has incomplete or missing dependencies")

validateBoard :: Board -> Either String ()
validateBoard board = do
    validateDependencies board
    validateCompletion board

addTask :: Task -> Board -> Either String Board
addTask task board = updated <$ validateBoard updated
    where
        updated = board ++ [task]

-- Remove a task only if no remaining task depends on it.
removeTask :: TaskId -> Board -> Either String Board
removeTask target board
    | isNothing (findTask target board) =
        Left ("No task exists with ID " ++ show target)
    | any (elem target . dependencies) remaining =
        Left ("Task " ++ show target ++ " is still required by other tasks")
    | otherwise = Right remaining
    where
        remaining = filter ((/= target) . taskId) board

-- Reopen completed dependants first, so no other task changes implicitly.
updateTaskStatus :: TaskId -> Status -> Board -> Either String Board
updateTaskStatus target newStatus board
    | isNothing (findTask target board) =
        Left ("No task exists with ID " ++ show target)
    | newStatus /= Done
    , Just dependent <- find (elem target . dependencies) (tasksByStatus Done board) =
        Left ("Reopen task " ++ show (taskId dependent) ++ " before task " ++ show target)
    | otherwise = updated <$ validateCompletion updated
    where
        updated = map update board

        update :: Task -> Task
        update task
            | taskId task == target = task { status = newStatus }
            | otherwise = task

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
