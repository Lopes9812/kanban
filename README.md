# Kanban Task Manager

A Haskell project for the Functional Programming course at UTAD. Each task has
an ID, a title, a status, a priority, an optional deadline and a list of tasks
it depends on.

The Phase 2 demonstration uses a sample board in memory. It shows how task
dependencies affect which tasks can be completed, reopened or removed.

## Run the project

Run these commands from the repository root with GHC. The project uses
`base` and `containers`, both included with GHC.

```sh
runghc -isrc app/Main.hs
runghc -isrc test/Spec.hs
```

To build standalone executables, run

```sh
ghc -Wall -isrc app/Main.hs -o haskban
ghc -Wall -isrc test/Spec.hs -o tests
```
The tests for `Reports.hs` are in a separate program, so they run without the
main suite:

```sh
runghc -isrc test/ReportsSpec.hs
```

It prints one line for every test, a total at the end, and exits with a nonzero
status if a test fails.

| Platform | Demonstration | Tests |
| --- | --- | --- |
| Windows PowerShell | `.\haskban.exe` | `.\tests.exe` |
| Linux or macOS | `./haskban` | `./tests` |

The demonstration includes deliberate errors to show how invalid operations
are handled. The test program reports each result and prints a single total
for both phases. Any failed test shows the expected and actual values and
causes the program to exit with a nonzero status.

## Board rules

Phase 1 introduced the task model, lookup by ID, direct and transitive
dependencies, cycle detection and dependency trees. Phase 2 adds board
validation, status changes, queries and statistics.

- Every task has a unique ID. Dependencies must exist and cannot form cycles,
  including a task depending on itself.
- A task can be added as `Done` or moved to `Done` only when all its dependencies
  are already `Done`.
- To reopen a task, first reopen any completed tasks that depend on it.
  Changing one task never changes the status of another.
- A task can be removed only when no other task depends on it.

Use `validateBoard` to check the IDs, dependencies and completion states of a
board constructed by hand. Starting from a valid board, `addTask`, `removeTask`
and `updateTaskStatus` return either an error (`Left`) or another valid board
(`Right`). A status change leaves the dependency graph intact, so it only needs
to check completion. Task lookup and tree construction use `Maybe` when a
result may be absent.

For example, tasks 1 and 2 are both complete on the sample board, and task 2
depends on task 1. Reopening task 1 first gives `Left "Reopen task 2 before task 1"`.
The following expression reopens them in the correct order. The second update
receives the board returned by the first.

```haskell
updateTaskStatus 2 Doing exampleBoard >>= updateTaskStatus 1 Todo
```

## Queries and statistics

| Function | Result |
| --- | --- |
| `blockedTasks` | Open tasks with at least one missing or unfinished dependency |
| `readyTasks` | Open tasks whose dependencies are all complete, including tasks with no dependencies |
| `overdueTasks` | All tasks with a deadline before the supplied date, including completed tasks |
| `tasksByStatus`, `tasksByPriority` | Tasks matching a status or priority |
| `countByStatus`, `countByPriority` | Number of matching tasks |
| `completionRate` | Percentage of completed tasks, or zero for an empty board |
| `readyHighPriority` | IDs of ready tasks with high priority |
| `countOverdueByPriority` | Number of open tasks of a given priority past their deadline |
| `blockedTasksByPriority` | Titles of blocked tasks ordered from low to high priority |

Open tasks have status `Todo` or `Doing`. Dates use zero-padded `YYYY-MM-DD`
strings so they can be compared directly. Tasks without a deadline are ignored
in date queries.

The demonstration uses 2026-11-16. Tasks 1, 2 and 3 are past their deadlines,
but only task 3 is still open. Tasks 3 and 5 are ready, and tasks 4 and 6 are
blocked. Two of the six tasks are complete (33.3%).

## Reports

`src/Reports.hs` turns the board into text. It does no IO: every function
receives data and returns a `String` without a final newline, so the caller
prints it with `putStrLn`. The filtering and the calculations are not written
again here. `Reports` calls the functions of `Domain` and only decides how the
results look.

| Function | Shows |
| --- | --- |
| `renderTask`, `renderTasks` | One task, or a list of tasks, one line per task |
| `renderBoard` | The board grouped as Todo, Doing and Done |
| `renderByStatus`, `renderByPriority`, `renderByStatusAndPriority` | Tasks selected with `tasksByStatus` and `tasksByPriority` |
| `renderReady`, `renderBlocked` | The results of `readyTasks` and `blockedTasks` |
| `renderOverdue` | Open tasks past their deadline, separated from Done tasks past their deadline |
| `renderDependencies` | Direct dependencies, transitive dependencies and the dependency tree of a task |
| `renderDependencyTree` | A dependency tree, indented one level for each dependency |
| `renderStatistics` | Counts by status and priority, completion percentage, and the number of ready, blocked and overdue tasks |

`overdueTasks` also returns completed tasks whose deadline has passed, so
`renderOverdue` shows two groups: open tasks that need attention and Done tasks
that are only past their date. `renderDependencies` reports an unavailable tree
instead of failing when `buildDependencyTree` returns `Nothing`, and it marks a
dependency that is not on the board as `(missing)`.

For example, `renderStatistics "2026-11-16" exampleBoard` gives:

```text
Tasks: 6
By status: Todo 2, Doing 2, Done 2
By priority: High 3, Medium 2, Low 1
Completion: 33.3% (2 of 6 done)
Ready: 2, blocked: 2, overdue (open): 1
```

`renderDependencies 6 exampleBoard` ends with the tree of task 6. A task that is
reached through two branches, such as task 1, appears in both:

```text
Dependency tree (depth 5):
  #6 Review the project [Todo]
    #4 Test the features [Todo]
      #3 Implement the features [Doing]
        #2 Model the data [Done]
          #1 Plan the project [Done]
    #5 Prepare the documentation [Doing]
      #1 Plan the project [Done]
```

## How the main functions work

Task 6 depends on tasks 4 and 5. Both branches eventually reach task 1. This
example illustrates why the dependency functions treat repeated IDs differently.

- `hasCycle` uses depth-first search. Reaching an ID on the current path means
  there is a cycle. Reaching an ID whose dependencies have already been checked
  is safe. The search uses `foldM` to pass the finished IDs between branches
  and stop on the first cycle.
- `transitiveDependencies` visits tasks with a queue and records each ID once.
  It returns the IDs in reverse order of discovery. Task 1 appears once in the
  result for task 6.
- `buildDependencyTree` builds children before parents and reuses the subtree
  for task 1 in both branches. `traverse` looks up all children in the order
  listed by the parent. If any lookup fails, the entire result is `Nothing`.
  Walking the resulting tree still follows every branch. The longest branch
  for task 6 has five levels.

For statistics, `completionRate` uses `foldr` to accumulate a pair of counts
(completed, total) in one pass. An empty board gives zero. The deadline filter
uses `maybe False (< today) . deadline` so a missing deadline fails the filter.

The tests include a board of 100 tasks where each task depends on the previous
two when available. They also check priority ordering with tasks supplied out
of order, including two tasks tied at the same priority.

## Project structure

| File | Responsibility |
| --- | --- |
| [src/Model.hs](src/Model.hs) | Task, status, priority, board and dependency tree types |
| [src/Domain.hs](src/Domain.hs) | Pure board operations, status rules, queries and statistics. Also exports the dependency functions used by the application |
| [src/Dependencies.hs](src/Dependencies.hs) | Dependency validation, graph traversal and tree construction |
| [src/Sample.hs](src/Sample.hs) | Example tasks, boards and an expected dependency tree |
| [app/Main.hs](app/Main.hs) | Console demonstration |
| [test/Spec.hs](test/Spec.hs) | Test cases, failure details and combined result |
| [src/Reports.hs](src/Reports.hs) | Pure functions that turn tasks, dependencies and statistics into text |
| [test/ReportsSpec.hs](test/ReportsSpec.hs) | Tests for the report functions, run separately from `test/Spec.hs` |
| [data/demo.txt](data/demo.txt) | Demonstration board with ten tasks |
