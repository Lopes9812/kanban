{-# LANGUAGE InstanceSigs #-}

module Reports
    ( renderTask, renderTasks, renderBoard
    , renderByStatus, renderByPriority, renderByStatusAndPriority
    , renderReady, renderBlocked, renderOverdue
    , renderDependencies, renderDependencyTree
    , renderStatistics, renderPlan, renderReport
    ) where

import Data.List (intercalate, sort)
import Text.Printf (printf)

import Model
import Domain

joinLines :: [String] -> String
joinLines = intercalate "\n"

indentBlock :: String -> String
indentBlock text = joinLines (map ("  " ++) (lines text))

titled :: String -> [Task] -> String
titled heading tasks =
    heading ++ " (" ++ show (length tasks) ++ ")\n"
    ++ indentBlock (renderTasks tasks)

renderDeadline :: Maybe String -> String
renderDeadline Nothing = "no deadline"
renderDeadline (Just date) = "due " ++ date

renderIds :: [TaskId] -> String
renderIds [] = "none"
renderIds ids = intercalate ", " (map show ids)

renderTask :: Task -> String
renderTask task =
    "#" ++ show (taskId task) ++ " " ++ title task
    ++ " (" ++ show (status task) ++ ", " ++ show (priority task) ++ ")"
    ++ ", " ++ renderDeadline (deadline task)
    ++ ", depends on: " ++ renderIds (dependencies task)

renderTasks :: [Task] -> String
renderTasks [] = "(none)"
renderTasks tasks = joinLines (map renderTask tasks)

renderBoard :: Board -> String
renderBoard board =
    intercalate "\n\n" (map group [Todo, Doing, Done])
    where
        group :: Status -> String
        group selected = titled (show selected) (tasksByStatus selected board)

-- A status and a priority both describe a group of tasks in a report.
class ReportGroup a where
    describe :: a -> String
    selectTasks :: a -> Board -> [Task]

instance ReportGroup Status where
    describe :: Status -> String
    describe s = "Status " ++ show s

    selectTasks :: Status -> Board -> [Task]
    selectTasks = tasksByStatus

instance ReportGroup Priority where
    describe :: Priority -> String
    describe p = "Priority " ++ show p

    selectTasks :: Priority -> Board -> [Task]
    selectTasks = tasksByPriority

renderGroup :: ReportGroup a => a -> Board -> String
renderGroup value board = titled (describe value) (selectTasks value board)

renderByStatus :: Status -> Board -> String
renderByStatus = renderGroup

renderByPriority :: Priority -> Board -> String
renderByPriority = renderGroup

renderByStatusAndPriority :: Status -> Priority -> Board -> String
renderByStatusAndPriority state level board = titled heading matches
    where
        heading = "Status " ++ show state ++ ", priority " ++ show level
        matches = tasksByPriority level (tasksByStatus state board)

renderReady :: Board -> String
renderReady board = titled "Ready tasks" (readyTasks board)

renderBlocked :: Board -> String
renderBlocked board = titled "Blocked tasks" (blockedTasks board)

-- Keep completed tasks past their date separate from open overdue tasks.
renderOverdue :: String -> Board -> String
renderOverdue today board =
    titled "Overdue tasks (open and past their deadline)"
           (overdueOpenTasks today board)
    ++ "\n\n"
    ++ titled "Past their deadline but already Done"
              (overdueTasks today (tasksByStatus Done board))

describeId :: Board -> TaskId -> String
describeId board target =
    case findTask target board of
        Nothing -> label ++ " (missing)"
        Just task -> label ++ " " ++ title task
    where
        label = "#" ++ show target

describeIds :: Board -> [TaskId] -> String
describeIds _ [] = "(none)"
describeIds board ids = joinLines (map (describeId board) ids)

renderDependencies :: TaskId -> Board -> String
renderDependencies target board =
    case findTask target board of
        Nothing -> "Task " ++ show target ++ " not found"
        Just task -> joinLines
            [ "Dependencies of #" ++ show target ++ " " ++ title task
            , "Direct dependencies:"
            , indentBlock (describeIds board (dependencies task))
            , "Transitive dependencies:"
            , indentBlock (describeIds board allIds)
            , treeSection
            ]
    where
        allIds = sort (transitiveDependencies target board)

        treeSection =
            case buildDependencyTree target board of
                Nothing -> "Dependency tree unavailable: the dependencies are circular or incomplete"
                Just tree -> treePreview tree

-- A small board can have exponentially many paths through shared tasks.
-- Stop before expanding a huge tree in the terminal.
treePreview :: DependencyTree -> String
treePreview tree
    | null rest = "Dependency tree (depth " ++ show (treeDepth tree) ++ "):\n" ++ preview
    | otherwise = "Dependency tree (first 200 lines):\n" ++ preview ++ "\n  ..."
    where
        (shown, rest) = splitAt 200 (treeLines tree)
        preview = joinLines (map ("  " ++) shown)

renderDependencyTree :: DependencyTree -> String
renderDependencyTree = joinLines . treeLines

treeLines :: DependencyTree -> [String]
treeLines = foldTree nodeLines
    where
        nodeLines :: Task -> [[String]] -> [String]
        nodeLines task children = label : map ("  " ++) (concat children)
            where
                label = "#" ++ show (taskId task) ++ " " ++ title task
                        ++ " [" ++ show (status task) ++ "]"

renderStatistics :: String -> Board -> String
renderStatistics today board = joinLines
    [ "Tasks: " ++ show total
    , "By status: " ++ intercalate ", " (map statusCount [Todo, Doing, Done])
    , "By priority: " ++ intercalate ", " (map priorityCount [High, Medium, Low])
    , "Completion: " ++ printf "%.1f%%" (completionRate board)
      ++ " (" ++ show (countByStatus Done board) ++ " of " ++ show total ++ " done)"
    , "Ready: " ++ show ready ++ ", blocked: " ++ show blocked
      ++ ", overdue (open): " ++ show overdue
    ]
    where
        total = length board
        ready = length (readyTasks board)
        blocked = length (blockedTasks board)
        overdue = length (overdueOpenTasks today board)

        statusCount :: Status -> String
        statusCount state = show state ++ " " ++ show (countByStatus state board)

        priorityCount :: Priority -> String
        priorityCount level = show level ++ " " ++ show (countByPriority level board)

-- The first group in the order can already be worked on.
renderPlan :: Maybe Int -> Board -> String
renderPlan limit board =
    case executionOrder board of
        Left err -> "Error: " ++ err
        Right tasks -> titled "Ready now" ready ++ "\n\n" ++ titled "After dependencies" later
            where
                selected = case limit of
                    Nothing -> tasks
                    Just n -> take n tasks
                ready = takeWhile (dependenciesDone board) selected
                later = drop (length ready) selected

renderReport :: String -> Board -> String
renderReport today board = intercalate "\n\n"
    [ "Kanban board - " ++ today
    , renderStatistics today board
    , renderBoard board
    , "Execution order"
    , renderPlan Nothing board
    , renderOverdue today board
    ]
