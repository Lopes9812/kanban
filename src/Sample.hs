module Sample where

import Model

task1, task2, task3, task4, task5, task6, task7 :: Task
task1 = Task 1 "Plan the project" Done High (Just "2026-11-10") []
task2 = Task 2 "Model the data" Done High (Just "2026-11-12") [1]
task3 = Task 3 "Implement the features" Doing High (Just "2026-11-15") [2]
task4 = Task 4 "Test the features" Todo Medium (Just "2026-11-18") [3]
task5 = Task 5 "Prepare the documentation" Doing Low Nothing [1]
task6 = Task 6 "Review the project" Todo Medium (Just "2026-11-20") [4,5]
task7 = Task 7 "Create tests" Todo Medium Nothing []

exampleBoard :: Board
exampleBoard = [task1, task2, task3, task4, task5, task6]

boardWithCycle :: Board
boardWithCycle =
    [ Task 1 "Duplicate task" Todo Low Nothing [10]
    , Task 10 "Cyclic task" Todo Low Nothing [1]
    ]

expectedTree :: DependencyTree
expectedTree = Node task4 [Node task3 [Node task2 [Node task1 []]]]

-- Each task depends on the previous two when they exist.
sharedBoard :: Int -> Board
sharedBoard n = map makeTask [1 .. n]
    where
        makeTask :: TaskId -> Task
        makeTask i = task7 { taskId = i, dependencies = previous i }

        previous :: TaskId -> [TaskId]
        previous 1 = []
        previous 2 = [1]
        previous i = [i - 2, i - 1]
