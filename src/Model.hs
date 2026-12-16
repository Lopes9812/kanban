{-# LANGUAGE InstanceSigs #-}

module Model where

type TaskId = Int

data Status = Todo | Doing | Done
    deriving (Eq, Show)

data Priority = Low | Medium | High
    deriving (Eq, Show)

instance Ord Priority where
    compare :: Priority -> Priority -> Ordering
    compare a b = compare (rank a) (rank b)
        where
            rank :: Priority -> Int
            rank Low = 1
            rank Medium = 2
            rank High = 3

data Task = Task
    { taskId       :: TaskId
    , title        :: String
    , status       :: Status
    , priority     :: Priority
    , deadline     :: Maybe String
    , dependencies :: [TaskId]
    } deriving (Eq)

instance Show Task where
    show :: Task -> String
    show task =
        "Task #" ++ show (taskId task) ++
        "\n  Title: " ++ title task ++
        "\n  Status: " ++ show (status task) ++
        "\n  Priority: " ++ show (priority task) ++
        "\n  Deadline: " ++ showDeadline (deadline task) ++
        "\n  Dependencies: " ++ showDependencies (dependencies task)

showDeadline :: Maybe String -> String
showDeadline Nothing = "Not set"
showDeadline (Just date) = date

showDependencies :: [TaskId] -> String
showDependencies [] = "none"
showDependencies ids = show ids

type Board = [Task]

data DependencyTree = Node Task [DependencyTree]
    deriving (Eq, Show)
