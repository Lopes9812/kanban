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

-- Two spaces in front of every line of a block
indentBlock :: String -> String
indentBlock = joinLines . map ("  " ++) . lines

-- A heading with the number of tasks, followed by the indented task lines
titled :: String -> [Task] -> String
titled heading tasks =
    heading ++ " (" ++ show (length tasks) ++ ")\n"
    ++ indentBlock (renderTasks tasks)

renderDeadline :: Maybe String -> String
renderDeadline = maybe "no deadline" ("due " ++)

renderIds :: [TaskId] -> String
renderIds [] = "none"
renderIds ids = intercalate ", " (map show ids)

-- One line per task, for example:
-- #3 Implement the features (Doing, High), due 2026-11-15, depends on: 2
renderTask :: Task -> String
renderTask task =
    "#" ++ show (taskId task) ++ " " ++ title task
    ++ " (" ++ show (status task) ++ ", " ++ show (priority task) ++ ")"
    ++ ", " ++ renderDeadline (deadline task)
    ++ ", depends on: " ++ renderIds (dependencies task)

renderTasks :: [Task] -> String
renderTasks [] = "(none)"
renderTasks tasks = joinLines (map renderTask tasks)

-- The board grouped by status: Todo, then Doing, then Done
renderBoard :: Board -> String
renderBoard board =
    intercalate "\n\n" (map group [Todo, Doing, Done])
    where
        group selected = titled (show selected) (tasksByStatus selected board)

-- A status and a priority both describe a group of tasks in a report.
class ReportGroup a where
    describe :: a -> String
    selectTasks :: a -> Board -> [Task]

instance ReportGroup Status where
    describe s = "Status " ++ show s
    selectTasks = tasksByStatus

instance ReportGroup Priority where
    describe p = "Priority " ++ show p
    selectTasks = tasksByPriority

renderGroup :: ReportGroup a => a -> Board -> String
renderGroup value = titled (describe value) . selectTasks value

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

-- overdueTasks returns every task whose deadline has passed, even if the task
-- is already Done. Two groups keep the difference clear: an open task past its
-- deadline needs attention, a Done task does not.
renderOverdue :: String -> Board -> String
renderOverdue today board =
    titled "Overdue tasks (open and past their deadline)"
           (overdueTasks today (openTasks board))
    ++ "\n\n"
    ++ titled "Past their deadline but already Done"
              (overdueTasks today (tasksByStatus Done board))

-- A task ID followed by its title, or a note when the task does not exist
describeId :: Board -> TaskId -> String
describeId board target =
    "#" ++ show target
    ++ maybe " (missing)" ((" " ++) . title) (findTask target board)

describeIds :: Board -> [TaskId] -> String
describeIds _ [] = "(none)"
describeIds board ids = joinLines (map (describeId board) ids)

-- Direct dependencies, transitive dependencies and the dependency tree of a task
renderDependencies :: TaskId -> Board -> String
renderDependencies target board =
    case findTask target board of
        Nothing -> "Task " ++ show target ++ " not found"
        Just task -> joinLines
            [ "Dependencies of #" ++ show target ++ " " ++ title task
            , "Direct dependencies:"
            , indentBlock (describeIds board (directDependencies target board))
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

-- Indent the lines of each child one level below its parent.
renderDependencyTree :: DependencyTree -> String
renderDependencyTree = joinLines . treeLines

treeLines :: DependencyTree -> [String]
treeLines = foldTree nodeLines
    where
        nodeLines task children =
            ("#" ++ show (taskId task) ++ " " ++ title task ++ " [" ++ show (status task) ++ "]")
            : map ("  " ++) (concat children)

-- Percentage with one decimal place, for example 33.3%
formatPercent :: Float -> String
formatPercent = printf "%.1f%%"

renderCounts :: [(String, Int)] -> String
renderCounts = intercalate ", " . map (\(label, n) -> label ++ " " ++ show n)

-- The date is needed to count the overdue tasks
renderStatistics :: String -> Board -> String
renderStatistics today board = joinLines
    [ "Tasks: " ++ show total
    , "By status: "
      ++ renderCounts (map (\s -> (show s, countByStatus s board)) [Todo, Doing, Done])
    , "By priority: "
      ++ renderCounts (map (\p -> (show p, countByPriority p board)) [High, Medium, Low])
    , "Completion: " ++ formatPercent (completionRate board)
      ++ " (" ++ show (countByStatus Done board) ++ " of " ++ show total ++ " done)"
    , "Ready: " ++ show (length (readyTasks board))
      ++ ", blocked: " ++ show (length (blockedTasks board))
      ++ ", overdue (open): " ++ show (length (overdueTasks today (openTasks board)))
    ]
    where
        total = length board

-- The first group in the order can already be worked on.
renderPlan :: Maybe Int -> Board -> String
renderPlan limit board =
    case executionOrder board of
        Left err -> "Error: " ++ err
        Right tasks ->
            let selected = maybe tasks (\n -> take n tasks) limit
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
