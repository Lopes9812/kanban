module Dependencies
    ( findTask, directDependencies, transitiveDependencies
    , validateDependencies, hasCycle, topologicalOrder, orderTasks
    , buildDependencyTree, foldTree, treeDepth
    ) where

import Data.List (find, partition)
import Model

findTask :: TaskId -> Board -> Maybe Task
findTask target board = find (\task -> taskId task == target) board

directDependencies :: TaskId -> Board -> [TaskId]
directDependencies target board =
    case findTask target board of
        Nothing -> []
        Just task -> dependencies task

-- The list of pending IDs works as a queue. Shared tasks are visited once.
transitiveDependencies :: TaskId -> Board -> [TaskId]
transitiveDependencies target board = walk [] (directDependencies target board)
    where
        walk :: [TaskId] -> [TaskId] -> [TaskId]
        walk seen [] = seen
        walk seen (current:rest)
            | current == target || current `elem` seen = walk seen rest
            | otherwise = walk (current : seen) (rest ++ next)
            where
                next = directDependencies current board

validateDependencies :: Board -> Either String ()
validateDependencies board =
    case topologicalOrder board of
        Left err -> Left err
        Right _ -> Right ()

topologicalOrder :: Board -> Either String [Task]
topologicalOrder board
    | any (<= 0) ids = Left "Task IDs must be positive"
    | hasDuplicates ids = Left "Board contains duplicate task IDs"
    | any (hasDuplicates . dependencies) board = Left "Repeated dependency"
    | any dependsOnItself board = Left "A task cannot depend on itself"
    | any missingDependency board = Left "Board contains a non-existing dependency"
    | length ordered < length board = Left "Board contains a dependency cycle"
    | otherwise = Right ordered
    where
        ids = map taskId board
        ordered = orderTasks board

        hasDuplicates :: Eq a => [a] -> Bool
        hasDuplicates [] = False
        hasDuplicates (x:xs) = x `elem` xs || hasDuplicates xs

        dependsOnItself :: Task -> Bool
        dependsOnItself task = taskId task `elem` dependencies task

        missingDependency :: Task -> Bool
        missingDependency task = any (`notElem` ids) (dependencies task)

-- Keep a separate list of pending IDs so the original tasks never change.
-- Only links inside this board matter here. A plan omits completed tasks.
orderTasks :: Board -> [Task]
orderTasks board = schedule (map (\t -> (t, pending t)) board)
    where
        ids = map taskId board

        pending :: Task -> [TaskId]
        pending task = filter (`elem` ids) (dependencies task)

        schedule :: [(Task, [TaskId])] -> [Task]
        schedule remaining
            | null ready = []
            | otherwise = ready ++ schedule (map removeReady waiting)
            where
                (free, waiting) = partition (\(_, deps) -> null deps) remaining
                ready = map fst free
                readyIds = map taskId ready

                removeReady :: (Task, [TaskId]) -> (Task, [TaskId])
                removeReady (task, deps) = (task, filter (`notElem` readyIds) deps)

hasCycle :: Board -> Bool
hasCycle board = length (orderTasks board) < length board

-- Build children before parents. A shared subtree can be looked up again.
buildDependencyTree :: TaskId -> Board -> Maybe DependencyTree
buildDependencyTree target board = build [] (orderTasks branch)
    where
        wanted = target : transitiveDependencies target board
        branch = filter (\task -> taskId task `elem` wanted) board

        build :: [(TaskId, DependencyTree)] -> [Task] -> Maybe DependencyTree
        build trees [] = lookup target trees
        build trees (task:rest) =
            case findChildren (dependencies task) trees of
                Nothing -> Nothing
                Just children ->
                    let tree = Node task children
                    in build ((taskId task, tree) : trees) rest

        findChildren :: [TaskId] -> [(TaskId, DependencyTree)] -> Maybe [DependencyTree]
        findChildren [] _ = Just []
        findChildren (childId:rest) trees = do
            child <- lookup childId trees
            others <- findChildren rest trees
            return (child : others)

foldTree :: (Task -> [a] -> a) -> DependencyTree -> a
foldTree combine (Node task children) = combine task results
    where
        results = map (foldTree combine) children

treeDepth :: DependencyTree -> Int
treeDepth = foldTree depth
    where
        depth :: Task -> [Int] -> Int
        depth _ [] = 1
        depth _ depths = 1 + maximum depths
