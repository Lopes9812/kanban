module Dependencies
    ( validateDependencies, hasCycle, transitiveDependencies
    , buildDependencyTree, treeDepth
    ) where

import Model
import Control.Monad (foldM)
import Data.List (foldl')
import Data.Maybe (isNothing)
import qualified Data.IntMap.Strict as Map
import qualified Data.IntSet as Set
import qualified Data.Sequence as Seq

type TaskIndex = Map.IntMap Task
type Traversal = (Set.IntSet, [Task])

indexTasks :: Board -> TaskIndex
indexTasks = foldr (\task -> Map.insert (taskId task) task) Map.empty

validateDependencies :: Board -> Either String ()
validateDependencies board
    | Map.size tasks /= length board =
        Left "Board contains duplicate task IDs"
    | any (\task -> taskId task `elem` dependencies task) board =
        Left "A task cannot depend on itself"
    | any (`Map.notMember` tasks) (concatMap dependencies board) =
        Left "Board contains a non-existing dependency"
    | containsCycle tasks =
        Left "Board contains a dependency cycle"
    | otherwise = Right ()
    where
        tasks = indexTasks board

-- Keep the original reverse breadth-first order, listing each ID only once.
transitiveDependencies :: TaskId -> Board -> [TaskId]
transitiveDependencies target board =
    walk (Set.singleton target) (Seq.fromList (deps target)) []
    where
        tasks = indexTasks board

        deps :: TaskId -> [TaskId]
        deps current = maybe [] dependencies (Map.lookup current tasks)

        walk :: Set.IntSet -> Seq.Seq TaskId -> [TaskId] -> [TaskId]
        walk _ Seq.Empty result = result
        walk seen (current Seq.:<| rest) result
            | Set.member current seen = walk seen rest result
            | otherwise = walk (Set.insert current seen) pending (current : result)
            where
                pending = foldl' (Seq.|>) rest (deps current)

hasCycle :: Board -> Bool
hasCycle = containsCycle . indexTasks

containsCycle :: TaskIndex -> Bool
containsCycle tasks = isNothing (dependencyOrder tasks (Map.keys tasks))

-- Visit dependencies before their parent. Only a repeat on the current path
-- is a cycle. A finished task can be shared by several branches.
dependencyOrder :: TaskIndex -> [TaskId] -> Maybe [Task]
dependencyOrder tasks roots = do
    (_, order) <- foldM (visit Set.empty) (Set.empty, []) roots
    return (reverse order)
    where
        visit :: Set.IntSet -> Traversal -> TaskId -> Maybe Traversal
        visit path result@(done, _) current
            | Set.member current path = Nothing
            | Set.member current done = Just result
            | Just task <- Map.lookup current tasks = do
                let visitChild = visit (Set.insert current path)
                (seen, order) <- foldM visitChild result (dependencies task)
                return (Set.insert current seen, task : order)
            | otherwise = Just result  -- Missing IDs are checked separately.

-- Build each reachable subtree once. A missing root or child gives Nothing.
buildDependencyTree :: TaskId -> Board -> Maybe DependencyTree
buildDependencyTree target board = do
    ordered <- dependencyOrder (indexTasks board) [target]
    trees <- foldM addTree Map.empty ordered
    Map.lookup target trees
    where
        addTree :: Map.IntMap DependencyTree -> Task -> Maybe (Map.IntMap DependencyTree)
        addTree trees task = do
            children <- traverse (`Map.lookup` trees) (dependencies task)
            return (Map.insert (taskId task) (Node task children) trees)

-- A leaf has depth one.
treeDepth :: DependencyTree -> Int
treeDepth (Node _ children) = 1 + foldr (max . treeDepth) 0 children
