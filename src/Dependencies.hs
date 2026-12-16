module Dependencies
    ( findTask, directDependencies, transitiveDependencies
    , validateDependencies, hasCycle, topologicalOrder, orderTasks
    , buildDependencyTree, foldTree, treeDepth
    ) where

import Data.List (find, nub, partition)
import Model

findTask :: TaskId -> Board -> Maybe Task
findTask target = find ((== target) . taskId)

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
            | otherwise = walk (current : seen) (rest ++ directDependencies current board)

validateDependencies :: Board -> Either String ()
validateDependencies board = do
    _ <- topologicalOrder board
    return ()

topologicalOrder :: Board -> Either String [Task]
topologicalOrder board
    | any (<= 0) ids = Left "Task IDs must be positive"
    | hasDuplicates ids = Left "Board contains duplicate task IDs"
    | any (hasDuplicates . dependencies) board = Left "Repeated dependency"
    | any (\t -> taskId t `elem` dependencies t) board = Left "A task cannot depend on itself"
    | any (`notElem` ids) (concatMap dependencies board) =
        Left "Board contains a non-existing dependency"
    | length ordered < length board = Left "Board contains a dependency cycle"
    | otherwise = Right ordered
    where
        ordered = orderTasks board
        ids = map taskId board
        hasDuplicates :: Eq a => [a] -> Bool
        hasDuplicates xs = length xs /= length (nub xs)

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
                (free, waiting) = partition (null . snd) remaining
                ready = map fst free
                done = map taskId ready
                removeReady :: (Task, [TaskId]) -> (Task, [TaskId])
                removeReady (task, deps) = (task, filter (`notElem` done) deps)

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
        build trees (task:rest) = do
            children <- mapM (`lookup` trees) (dependencies task)
            let tree = Node task children
            build ((taskId task, tree) : trees) rest

foldTree :: (Task -> [a] -> a) -> DependencyTree -> a
foldTree combine (Node task children) = combine task (map (foldTree combine) children)

-- The zero makes a leaf have depth one.
treeDepth :: DependencyTree -> Int
treeDepth = foldTree (\_ depths -> 1 + maximum (0 : depths))
