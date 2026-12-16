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
renderByStatusAndPriority selectedStatus selectedPriority board =
    titled ("Status " ++ show selectedStatus ++ ", priority " ++ show selectedPriority)
           (tasksByPriority selectedPriority (tasksByStatus selectedStatus board))

renderReady :: Board -> String
renderReady = titled "Ready tasks" . readyTasks

renderBlocked :: Board -> String
renderBlocked = titled "Blocked tasks" . blockedTasks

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
            , indentBlock (describeIds board (sort (transitiveDependencies target board)))
            , treeSection
            ]
    where
        treeSection =
            case buildDependencyTree target board of
                Nothing -> "Dependency tree unavailable: the dependencies are circular or incomplete"
                Just tree -> treePreview tree

-- A small board can have exponentially many paths through shared tasks.
-- Stop before expanding a huge tree in the terminal.
treePreview :: DependencyTree -> String
treePreview tree =
    case splitAt 200 (treeLines tree) of
        (shown, []) -> "Dependency tree (depth " ++ show (treeDepth tree) ++ "):\n"
                       ++ joinLines (map ("  " ++) shown)
        (shown, _) -> "Dependency tree (first 200 lines):\n"
                      ++ joinLines (map ("  " ++) shown) ++ "\n  ..."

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

formatPercent :: Float -> String
formatPercent = printf "%.1f%%"

renderCounts :: [(String, Int)] -> String
renderCounts counts = intercalate ", " (map showCount counts)
    where
        showCount :: (String, Int) -> String
        showCount (label, n) = label ++ " " ++ show n

renderStatistics :: String -> Board -> String
renderStatistics today board = joinLines
    [ "Tasks: " ++ show total
    , "By status: " ++ renderCounts (map statusCount [Todo, Doing, Done])
    , "By priority: " ++ renderCounts (map priorityCount [High, Medium, Low])
    , "Completion: " ++ formatPercent (completionRate board)
      ++ " (" ++ show (countByStatus Done board) ++ " of " ++ show total ++ " done)"
    , "Ready: " ++ show ready ++ ", blocked: " ++ show blocked
      ++ ", overdue (open): " ++ show overdue
    ]
    where
        total = length board
        ready = length (readyTasks board)
        blocked = length (blockedTasks board)
        overdue = length (overdueOpenTasks today board)

        statusCount :: Status -> (String, Int)
        statusCount s = (show s, countByStatus s board)

        priorityCount :: Priority -> (String, Int)
        priorityCount p = (show p, countByPriority p board)

-- The first group in the order can already be worked on.
renderPlan :: Maybe Int -> Board -> String
renderPlan limit board =
    case executionOrder board of
        Left err -> "Error: " ++ err
        Right tasks ->
            let selected = case limit of
                    Nothing -> tasks
                    Just n -> take n tasks
                ready = takeWhile (dependenciesDone board) selected
                later = drop (length ready) selected
            in titled "Ready now" ready ++ "\n\n" ++ titled "After dependencies" later

renderReport :: String -> Board -> String
renderReport today board = intercalate "\n\n"
    [ "Kanban board - " ++ today
    , renderStatistics today board
    , renderBoard board
    , "Execution order"
    , renderPlan Nothing board
    , renderOverdue today board
    ]
