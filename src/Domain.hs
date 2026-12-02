module Domain where

import Model
import Data.List (nub, sortBy)

-- Find a task by ID, returning Nothing when it does not exist.
findTask :: TaskId -> Board -> Maybe Task
findTask _ [] = Nothing
findTask target (task:tasks)
    | taskId task == target = Just task
    | otherwise = findTask target tasks

-- Insert a task only if the resulting board is valid.
addTask :: Task -> Board -> Either String Board
addTask task board =
    case validateBoard updatedBoard of
        Left err -> Left err
        Right () -> Right updatedBoard
    where
        updatedBoard = board ++ [task]

-- Remove a task only if no remaining task depends on it.
removeTask :: TaskId -> Board -> Either String Board
removeTask target board
    | not (any ((== target) . taskId) board) =
        Left ("No task exists with ID " ++ show target)
    | any (elem target . dependencies) remaining =
        Left ("Task " ++ show target ++ " is still required by other tasks")
    | otherwise = Right remaining
    where
        remaining = filter ((/= target) . taskId) board

-- Change a task's status, requiring completed dependencies before Done.
updateTaskStatus :: TaskId -> Status -> Board -> Either String Board
updateTaskStatus target newStatus board =
    case findTask target board of
        Nothing -> Left ("No task exists with ID " ++ show target)
        Just task
            | newStatus == Done && not (all dependencyDone (dependencies task)) ->
                Left ("Task " ++ show target ++ " has incomplete or missing dependencies")
            | otherwise -> Right (map update board)
    where
        dependencyDone :: TaskId -> Bool
        dependencyDone depId =
            maybe False ((== Done) . status) (findTask depId board)

        update :: Task -> Task
        update task
            | taskId task == target = task { status = newStatus }
            | otherwise = task

-- Check the structural consistency of a board before accepting it.
validateBoard :: Board -> Either String ()
validateBoard board
    | length ids /= length (nub ids) =
        Left "Board contains duplicate task IDs"
    | any (\task -> taskId task `elem` dependencies task) board =
        Left "A task cannot depend on itself"
    | any (`notElem` ids) (concatMap dependencies board) =
        Left "Board contains a non-existing dependency"
    | hasCycle board =
        Left "Board contains a dependency cycle"
    | otherwise = Right ()
    where
        ids = map taskId board

tasksByStatus :: Status -> Board -> [Task]
tasksByStatus selectedStatus board =
    filter (\task -> status task == selectedStatus) board

tasksByPriority :: Priority -> Board -> [Task]
tasksByPriority selectedPriority board =
    filter (\task -> priority task == selectedPriority) board

-- Return the IDs of a task's immediate dependencies.
directDependencies :: TaskId -> Board -> [TaskId]
directDependencies target board =
    case findTask target board of
        Nothing -> []
        Just task -> dependencies task

countByStatus :: Status -> Board -> Int
countByStatus selectedStatus board =
    length (tasksByStatus selectedStatus board)

countByPriority :: Priority -> Board -> Int
countByPriority selectedPriority =
    length . tasksByPriority selectedPriority

-- Explore all reachable dependencies, visiting each ID at most once.
transitiveDependencies :: TaskId -> Board -> [TaskId]
transitiveDependencies target board =
    filter (/= target) (walk (directDependencies target board) [target] board)
    where
        walk :: [TaskId] -> [TaskId] -> Board -> [TaskId]
        walk [] visited _ = visited
        walk (current:remaining) visited currentBoard
            | elem current visited =
                walk remaining visited currentBoard
            | otherwise =
                walk (remaining ++ directDependencies current currentBoard)
                     (current:visited)
                     currentBoard

-- A cycle exists when a dependency repeats on the current DFS path.
hasCycle :: Board -> Bool
hasCycle board = any (visit [] . taskId) board
    where
        visit :: [TaskId] -> TaskId -> Bool
        visit path target =
            target `elem` path ||
            any (visit (target : path)) (directDependencies target board)

-- Build a dependency tree, rejecting missing tasks and circular paths.
buildDependencyTree :: TaskId -> Board -> Maybe DependencyTree
buildDependencyTree target board = build target []
    where
        build :: TaskId -> [TaskId] -> Maybe DependencyTree
        build current path
            | current `elem` path = Nothing
            | otherwise =
                case findTask current board of
                    Nothing -> Nothing
                    Just task ->
                        let deps = dependencies task
                            newPath = current : path
                        in case buildChildren deps newPath of
                            Nothing -> Nothing
                            Just children -> Just (Node task children)

        buildChildren :: [TaskId] -> [TaskId] -> Maybe [DependencyTree]
        buildChildren [] _ = Just []
        buildChildren (current:remaining) path =
            case build current path of
                Nothing -> Nothing
                Just tree ->
                    case buildChildren remaining path of
                        Nothing -> Nothing
                        Just rest -> Just (tree : rest)

-- Compute the number of levels in a dependency tree.
treeDepth :: DependencyTree -> Int
treeDepth (Node _ []) = 1
treeDepth (Node _ children) = 1 + maximum (map treeDepth children)

blockedTasks :: Board -> [Task]
blockedTasks board =
    filter aux board
    where
        aux :: Task -> Bool
        aux task =
            any (\depId ->
                case findTask depId board of
                    Nothing  -> True
                    Just dep -> status dep /= Done
                ) (dependencies task) 

readyTasks :: Board -> [Task]
readyTasks board =
    filter aux board
    where
        aux :: Task -> Bool
        aux task = 
            status task /= Done &&
            all (\depId ->
                case findTask depId board of
                    Nothing  -> False
                    Just dep -> status dep == Done
                ) (dependencies task)

overdueTasks :: String -> Board -> [Task]
overdueTasks currentDate board =
    filter aux board
    where
        aux :: Task -> Bool
        aux task =
            case deadline task of
                Nothing   -> False
                Just date -> date < currentDate

completionRate :: Board -> Float
completionRate [] = 0
completionRate board =
    (fromIntegral (countByStatus Done board) / fromIntegral (length board)) * 100

-- Pipeline 1: Checks what high-priority tasks are ready to be completed (tasks which are not currently ready, but whose dependencies are)
readyHighPriority :: Board -> [TaskId]
readyHighPriority board =
    (map taskId . tasksByPriority High . readyTasks) board

-- Pipeline 2: Counts how many tasks of a certain priority (chosen by the user as input) are currently overdue and not listed as "done"
countOverdueByPriority :: String -> Priority -> Board -> Int
countOverdueByPriority currentDate selectedPriority =
    foldr (\_ acc -> acc + 1) 0 . filter (\task -> status task /= Done) . tasksByPriority selectedPriority . overdueTasks currentDate

-- Pipeline 3: Gives a list of titles of blocked tasks (tasks whose dependencies aren't completed), organized by priority
blockedTasksByPriority :: Board -> [String]
blockedTasksByPriority =
    map title .
    sortBy (\task1 task2 -> compare (priority task1) (priority task2)) . blockedTasks
